---
title: Part III - 分散ワードカウント
description: サーバーとワーカーによる MapReduce を Python・Scala・Rust で実装する
published: true
date: 2026-12-27T07:00:00.000Z
tags: concurrency, mapreduce, distributed, asyncio, tokio
editor: markdown
dateCreated: 2026-12-27T07:00:00.000Z
---

# Part III: 分散ワードカウント

## 概要

本章では、多数のテキストファイルから単語の出現回数を数える処理を、サーバーと複数のワーカーに分散させます。行列の乗算ではプールに任せていた割り当てを、自分で作ったスケジューラが担います。

---

## 問題

入力は 45 個のテキストファイルです。大文字と小文字は区別せず、句読点は無視します。

```
入力: "99 little bugs in the code... 127 little bugs in the code..."
出力: {"99": 1, "little": 2, "bugs": 2, "in": 2, "the": 2, "code": 2, "127": 1}
```

### 逐次処理版

ファイルを順に読み、辞書の値を増やします。

**Python**

```python
def wordcount(filenames: T.List[str]) -> Occurrences:
    """Calculates the word count of given files."""
    word_counts = {}
    for filename in filenames:
        print(f"Calculating {filename}")
        with open(filename, "r", encoding=ENCODING) as file:
            for line in file:
                # Split line into words using regex
                words = re.split(r"\W+", line)
                for word in words:
                    word = word.lower()
                    # Count the word if it is not empty
                    if word != "":
                        word_counts[word] = 1 + word_counts.get(word, 0)
    return word_counts
```

### 移植の落とし穴: 「単語」の定義

Python の `\W+` を Scala と Rust の正規表現にそのまま移すと、件数が合いません。

| 分割方法 | 単語の種類 | 総数 |
|----------|------------|------|
| Python `\W+` | 25,146 | 541,818 |
| Scala `\W+` | 24,352 | 538,157 |
| Scala `\W+`（`UNICODE_CHARACTER_CLASS`） | 25,121 | 541,631 |
| Rust `regex` クレートの `\W+` | 25,121 | 541,631 |

Python は `¾` や `¹` も単語の文字とみなし、Java と Rust の正規表現は区切りとみなすためです。そこで、文字の種類を明示しました。

**Scala**

```scala
// Python's `\W+` keeps every numeric character, such as `¾`, inside a word.
// `\W` of java.util.regex does not, even with UNICODE_CHARACTER_CLASS.
private val NonWord = "[^\\p{L}\\p{N}_]+".r

/** Split a text into lower-case words */
def words(text: String): Array[String] =
  NonWord.split(text).filter(_.nonEmpty).map(_.toLowerCase(Locale.ROOT))
```

**Rust**

```rust
/// Split a text into lower-case words.
///
/// Python's `\W+` keeps every numeric character, such as `¾`, inside a word.
/// `char::is_alphanumeric` does too, while `\W` of the `regex` crate does not.
pub fn words(text: &str) -> impl Iterator<Item = String> + '_ {
    text.split(|c: char| !c.is_alphanumeric() && c != '_')
        .filter(|word| !word.is_empty())
        .map(str::to_lowercase)
}
```

これで 3 言語の結果が、全単語の件数まで一致します。この一致をテストに組み込み、分散版の正しさの基準にも使います。

---

## 設計

### 1. 分割

処理を **Map** と **Reduce** の 2 種類に分けます。

- **Map**: ファイルを 1 つ読み、単語ごとに `(単語, 1)` を出力する
- **Reduce**: 同じ単語の値を合計する

Map はファイルごとに独立しているので、ワーカーを増やすほど多くのファイルを同時に処理できます。

### 2. 通信

Map と Reduce は別のコンピュータで動く可能性があり、メモリを共有できません。中間結果は全員が読めるストレージにファイルとして書き、サーバーとの通信では**ファイルの場所だけ**を送ります。

ワーカーの処理時間はばらばらなので、通信は非同期にします。サーバーは 1 つのワーカーを待つ間も、他のワーカーに応答できます。

### 3. 凝集化

`(the, 1)` をそのまま書き出すと、中間結果は入力より大きくなります。そこで Map の直後に、同じワーカーの中で `(the, 487)` のように合計しておきます。これを **Combine** と呼びます。

量が減るので、Reduce は 1 つのタスクにまとめます。

### 4. マッピング

ファイルの大きさは事前にわかりません。中央スケジューラが、手の空いたワーカーに次のファイルを渡します。速いワーカーほど多く処理するので、負荷は自然に均されます。

```mermaid
sequenceDiagram
    participant W1 as ワーカー 1
    participant S as サーバー
    participant W2 as ワーカー 2
    W1->>S: 接続
    S->>W1: map（ファイル 0）
    W2->>S: 接続
    S->>W2: map（ファイル 1）
    W1->>S: mapdone（中間ファイル 0）
    S->>W1: disconnect（残りのファイルなし）
    W2->>S: mapdone（中間ファイル 1）
    S->>W2: reduce（中間ファイル 0, 1）
    W2->>S: reducedone（結果ファイル）
    S->>W2: disconnect
```

---

## プロトコル

メッセージは `コマンド:JSON` の後に、終わりの目印 `EOF` を付けます。

| 送信元 | メッセージ | 意味 |
|--------|------------|------|
| サーバー | `map:[0,"a.txt"]EOF` | ファイル 0 を Map する |
| サーバー | `reduce:{"0":"x.json"}EOF` | 中間ファイルを Reduce する |
| サーバー | `disconnectEOF` | 仕事は終わり |
| ワーカー | `mapdone:[0,"x.json"]EOF` | Map が終わった |
| ワーカー | `reducedone:["0","result.json"]EOF` | Reduce が終わった |

3 言語で同じ形式にしたので、**異なる言語のサーバーとワーカーを組み合わせられます**。Python・Scala・Rust のワーカーを 1 つのサーバーに同時につなぎ、どの言語のサーバーでも正しく集計できることを確認しました。

### メッセージの型

Python はコマンドをバイト列として比較します。Scala と Rust は、メッセージの種類を列挙型で表します。

**Scala**

```scala
/** Sent by the server */
enum Command:
  case MapTask(id: Int, file: String)
  case ReduceTask(files: MapResults)
  case Disconnect

/** Sent by a worker */
enum Reply:
  case MapDone(id: Int, file: String)
  case ReduceDone(file: String)
```

**Rust**

```rust
/// Sent by the server.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Command {
    Map { id: usize, file: String },
    Reduce(MapResults),
    Disconnect,
}

/// Sent by a worker.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reply {
    MapDone { id: usize, file: String },
    ReduceDone { file: String },
}
```

列挙型なら、処理し忘れたメッセージをコンパイラが教えてくれます。`Disconnect` の処理を消すと、Rust はコンパイルエラー、Scala は警告になります。Python では、実行してそのメッセージが届くまでわかりません。

### TCP にはメッセージの境界がない

TCP が届けるのはバイトの列で、メッセージの単位ではありません。1 つのメッセージが 2 回に分かれて届くことも、2 つのメッセージが 1 回で届くこともあります。

参考元の Python 版は、この場合を扱いきれていません。

```python
def data_received(self, data: bytes) -> None:
    self.buffer += data
    if END_MSG in self.buffer:
        if b":" not in data:
            # No data to be unpickled
            command, _ = self.buffer.split(END_MSG, 1)
            data = None
        else:
            # Deserialize the data and split it from the command
            command, data = self.buffer.split(b":", 1)
            data, self.buffer = data.split(END_MSG, 1)
            data = json.loads(data.decode())
        self.process_command(command, data)
```

| 届き方 | Python 版の動作 |
|--------|-----------------|
| `map:[0, "a.txt"]EOF` | 正しく処理する |
| `map:[0, "a` と `.txt"]EOF` | `:` を最後に届いた分からしか探さず、全体をコマンド名とみなす |
| 2 つのメッセージが同時に届く | 1 つ目だけを処理する |

同じマシンの中の短いメッセージでは、ほとんど起きません。ネットワーク越しに使い始めてから現れる種類の不具合です。

Scala 版と Rust 版では、受信したバイトをためて、完成したメッセージだけを取り出す部品を分けました。

**Scala**

```scala
final class FrameBuffer:
  private var bytes = Array.emptyByteArray

  def push(received: Array[Byte]): Unit =
    bytes = bytes ++ received

  /** Remove the next complete message, without its end marker */
  def nextFrame(): Option[String] =
    bytes.indexOfSlice(Protocol.EndMessage) match
      case -1 => None
      case end =>
        val frame = new String(bytes, 0, end, UTF_8)
        bytes = bytes.drop(end + Protocol.EndMessage.length)
        Some(frame)
```

**Rust**

```rust
#[derive(Debug, Default)]
pub struct FrameBuffer {
    bytes: Vec<u8>,
}

impl FrameBuffer {
    pub fn push(&mut self, bytes: &[u8]) {
        self.bytes.extend_from_slice(bytes);
    }

    /// Remove the next complete message, without its end marker.
    pub fn next_frame(&mut self) -> Option<Vec<u8>> {
        let end = self
            .bytes
            .windows(END_MSG.len())
            .position(|window| window == END_MSG)?;
        let frame = self.bytes[..end].to_vec();
        self.bytes.drain(..end + END_MSG.len());
        Some(frame)
    }
}
```

ソケットから切り離したので、「1 バイトずつ届く」「2 件まとめて届く」という状況もテストで簡単に作れます。

---

## スケジューラ

スケジューラは 4 つの状態を持ちます。`MAPPING` の間は、空いたワーカーに次のファイルを割り当て続けます。

```mermaid
stateDiagram-v2
    [*] --> START
    START --> MAPPING: 最初のワーカーが接続
    MAPPING --> REDUCING: 全ファイルの Map が完了
    REDUCING --> FINISHED: Reduce が完了
    FINISHED --> [*]
```

**Python**

```python
def get_next_task(self) -> T.Tuple[bytes, T.Any]:
    """Returns the next task to be executed by a worker."""
    if self.state == State.START:
        print("STARTED")
        self.state = State.MAPPING

    if self.state == State.MAPPING:
        try:
            # Get the next item from the data source and assign it to
            # a worker
            map_item = next(self.file_locations)
            self.working_maps[map_item[0]] = map_item[1]
            return b"map", map_item
        except StopIteration:
            # If all items have been assigned, move to the reducing
            # state
            if len(self.working_maps) > 0:
                return b"disconnect", None
            self.state = State.REDUCING

    if self.state == State.REDUCING:
        # If in the reducing state, return the results of the mapping
        # phase to the worker
        return b"reduce", self.map_results

    if self.state == State.FINISHED:
        print("FINISHED.")
        asyncio.get_running_loop().stop()
        return b"disconnect", None
```

ファイルを配り終えても Map 中のワーカーが残っていれば、手の空いたワーカーを切断します。最後に Map を終えたワーカーが、続けて Reduce を担当します。

**Scala**

```scala
/** The next task for a worker that has nothing to do */
def nextTask(): Command = synchronized:
  if currentState == State.Start then currentState = State.Mapping
  currentState match
    case State.Start | State.Mapping =>
      waiting.removeHeadOption() match
        case Some((file, id)) =>
          working += id
          Command.MapTask(id, file)
        // Another worker still maps. The last one gets the reduce task.
        case None if working.nonEmpty => Command.Disconnect
        case None =>
          currentState = State.Reducing
          Command.ReduceTask(mapResults)
    // There is only one reduce task, and it is already assigned.
    case State.Reducing | State.Finished => Command.Disconnect
```

**Rust**

```rust
/// The next task for a worker that has nothing to do.
pub fn next_task(&mut self) -> Command {
    if self.state == State::Start {
        self.state = State::Mapping;
    }
    match self.state {
        State::Start | State::Mapping => match self.waiting.pop_front() {
            Some((id, file)) => {
                self.working.insert(id);
                Command::Map { id, file }
            }
            // Another worker still maps. The last one gets the reduce task.
            None if !self.working.is_empty() => Command::Disconnect,
            None => {
                self.state = State::Reducing;
                Command::Reduce(self.map_results.clone())
            }
        },
        // There is only one reduce task, and it is already assigned.
        State::Reducing | State::Finished => Command::Disconnect,
    }
}
```

Python 版との違いが 1 つあります。Reduce の実行中に新しいワーカーが接続すると、Python 版は Reduce をもう一度割り当てます。Scala 版と Rust 版は切断を指示し、2 つのワーカーが同じ結果ファイルに書くことを防ぎます。

---

## サーバー

スケジューラは、すべての接続から使われる共有状態です。守り方に、言語の特徴が最もはっきり現れます。

**Python**: イベントループは 1 つのスレッドで動き、メソッドの実行中に他の処理が割り込みません。ロックは不要です。

```python
def start_new_task(self) -> None:
    """Sends the next task to the worker."""
    command, data = self.scheduler.get_next_task()
    self.send_command(command=command, data=data)

def process_command(self, command: bytes,
                    data: FileWithId = None) -> None:
    """Processes the response from the worker, updating the state
    of the scheduler and sending the next task if necessary."""
    if command == b"mapdone":
        self.scheduler.map_done(data)
        self.start_new_task()
    elif command == b"reducedone":
        self.scheduler.reduce_done()
        self.start_new_task()
    else:
        print(f"Unknown command received: {command}")
```

**Scala**: 接続ごとにスレッドを割り当てます。スケジューラのすべてのメソッドを `synchronized` で囲み、状態は `private` にして外から触れないようにしています。

```scala
/** Give tasks to one worker until it disconnects */
private def handleWorker(socket: Socket, scheduler: Scheduler): Unit =
  Using.resource(socket): _ =>
    val connection = Connection(socket)
    connection.send(Protocol.encode(scheduler.nextTask()))
    connection.foreachFrame: frame =>
      Protocol.decodeReply(frame) match
        case Right(Reply.MapDone(id, file)) => scheduler.mapDone(id, file)
        case Right(Reply.ReduceDone(_))     => scheduler.reduceDone()
        case Left(error) => throw IOException(s"Unknown message received: ${error.frame}")
      connection.send(Protocol.encode(scheduler.nextTask()))
      true
```

**Rust**: Tokio のタスクで接続を処理し、スケジューラは `Mutex` の中に入れます。

```rust
/// Give tasks to one worker until it disconnects. Returns the state at that time.
async fn handle_worker(mut stream: TcpStream, scheduler: &Mutex<Scheduler>) -> io::Result<State> {
    let mut frames = FrameBuffer::default();
    let mut chunk = [0; 4096];

    let first_task = scheduler.lock().unwrap().next_task();
    stream.write_all(&first_task.encode()).await?;
    loop {
        let received = stream.read(&mut chunk).await?;
        if received == 0 {
            return Ok(scheduler.lock().unwrap().state());
        }
        frames.push(&chunk[..received]);
        while let Some(frame) = frames.next_frame() {
            let reply = Reply::decode(&frame)?;
            // The lock is released at the end of the block, before the await.
            let task = {
                let mut scheduler = scheduler.lock().unwrap();
                match reply {
                    Reply::MapDone { id, file } => scheduler.map_done(id, file),
                    Reply::ReduceDone { .. } => scheduler.reduce_done(),
                }
                scheduler.next_task()
            };
            stream.write_all(&task.encode()).await?;
        }
    }
}
```

| 観点 | Python | Scala | Rust |
|------|--------|-------|------|
| 接続の処理 | イベントループ | 接続ごとにスレッド | 非同期タスク |
| 共有状態の守り方 | 1 スレッドなので競合しない | `synchronized` | `Mutex` |
| 守り忘れたとき | 途中で `await` を挟むと競合しうる | コンパイルは通り、実行時に壊れうる | コンパイルできない |

Rust の `Mutex<Scheduler>` は、`lock()` を呼ばないと中身に触れません。Scala の `synchronized` は書き忘れても動いてしまうため、保護する範囲を 1 つのクラスに閉じ込めることが重要です。

---

## ワーカー

ワーカーは、命令を受け取り、実行し、結果の場所を返す処理を繰り返します。Map、Combine、Reduce は次のとおりです。

**Python**

```python
def mapfn(self, filename: str) -> T.Dict[str, T.List[int]]:
    """The map function for the MapReduce job."""
    print(f"Running map for {filename}")
    word_counts: T.Dict[str, T.List[int]] = {}
    with open(filename, "r", encoding=ENCODING) as f:
        for line in f:
            words = re.split(r"\W+", line)
            for word in words:
                word = word.lower()
                if word != "":
                    if word not in word_counts:
                        word_counts[word] = []
                    word_counts[word].append(1)
    return word_counts

def combinefn(self, results: T.Dict[str, T.List[int]]) -> Occurrences:
    """The combine function for the MapReduce job."""
    combined_results: Occurrences = {}
    for key in results.keys():
        combined_results[key] = sum(results[key])
    return combined_results

def reducefn(self, map_files: T.Dict[str, str]) -> Occurrences:
    """The reduce function for the MapReduce job."""
    reduced_result: Occurrences = {}
    for filename in map_files.values():
        with open(filename, "r") as f:
            print(f"Running reduce for {filename}")
            d = json.load(f)
            for k, v in d.items():
                reduced_result[k] = v + reduced_result.get(k, 0)
    return reduced_result
```

**Scala**

```scala
/** Map: emit a 1 for each occurrence of a word */
def mapFn(text: String): Map[String, Seq[Int]] =
  WordCountSeq.words(text).toSeq.groupMap(identity)(_ => 1)

/** Combine: add up the ones locally, so that less data goes to the reduce task */
def combineFn(results: Map[String, Seq[Int]]): Occurrences =
  results.map((word, ones) => word -> ones.sum)

/** Reduce: merge the intermediate files into one result */
def reduceFn(files: Iterable[Path]): Occurrences =
  WordCountSeq.sumCounts(files.iterator.flatMap(readOccurrences))
```

**Rust**

```rust
/// Map: emit a 1 for each occurrence of a word.
pub fn map_fn(text: &str) -> HashMap<String, Vec<usize>> {
    let mut results: HashMap<String, Vec<usize>> = HashMap::new();
    for word in words(text) {
        results.entry(word).or_default().push(1);
    }
    results
}

/// Combine: add up the ones locally, so that less data goes to the reduce task.
pub fn combine_fn(results: HashMap<String, Vec<usize>>) -> Occurrences {
    results
        .into_iter()
        .map(|(word, ones)| (word, ones.iter().sum()))
        .collect()
}

/// Reduce: merge the intermediate files into one result.
pub fn reduce_fn(files: &MapResults) -> io::Result<Occurrences> {
    let mut result = Occurrences::new();
    for file in files.values() {
        for (word, count) in read_occurrences(Path::new(file))? {
            *result.entry(word).or_insert(0) += count;
        }
    }
    Ok(result)
}
```

Map が `[1, 1, 1]` のようなリストを作り、Combine が合計します。最初から数えれば速くなりますが、2 つの段階を見分けられるように、参考元の構造を残しています。

---

## 実行方法

サーバーを起動してから、別のターミナルでワーカーを必要な数だけ起動します。

```bash
# Python（apps/python/Chapter 13/wordcount で実行）
mkdir -p temp
python3 server.py
python3 worker.py

# Rust（apps/rust で実行）
cargo run --release --bin ch13_server -- "../python/Chapter 13/wordcount/input_files"
cargo run --release --bin ch13_worker
```

Scala は `apps/scala` で sbt を起動し、サーバーとワーカーで別の sbt を使います。

```
runMain concurrency.ch13.mapreduce.wordCountServer "../python/Chapter 13/wordcount/input_files"
runMain concurrency.ch13.mapreduce.wordCountWorker
```

---

## 計測結果

4 コアの 1 台で、プロセスの起動から結果の書き込みまでを 5 回計測した中央値です。単位は秒です。

| データ量 | 言語 | 逐次 | 1 ワーカー | 2 ワーカー | 4 ワーカー |
|----------|------|-----:|-----:|-----:|-----:|
| 3.4 MB（45 ファイル） | Python | 0.18 | 0.31 | 0.21 | 0.19 |
| 3.4 MB（45 ファイル） | Scala | 0.44 | 0.88 | 0.94 | 1.24 |
| 3.4 MB（45 ファイル） | Rust | 0.03 | 0.09 | 0.06 | 0.04 |
| 68 MB（900 ファイル） | Python | 3.32 | 4.71 | 2.62 | 1.72 |
| 68 MB（900 ファイル） | Scala | 2.37 | 5.19 | 3.86 | 4.02 |
| 68 MB（900 ファイル） | Rust | 0.60 | 1.73 | 1.08 | 0.76 |

### 読み取れること

- **3.4 MB では、分散が割に合わない**。Python の 4 ワーカーがかろうじて逐次版に並ぶ程度です。
- **68 MB では、Python だけが分散で速くなった**。4 ワーカーで逐次版の約 1.9 倍です。
- **Rust は、分散すると逐次版より遅い**。逐次版が速いため、中間結果を JSON で書き、読み直すコストを取り返せないと考えられます。
- **Scala は JVM の起動が重い**。ワーカーを増やすたびに JVM が立ち上がり、最適化も一からやり直しになります。短時間で終わる処理をプロセスに分ける構成とは相性がよくありません。1 つの JVM を動かし続ける使い方なら、結果は変わります。

分散処理が効くのは、1 台に収まらないデータを扱うときか、1 件あたりの処理が重いときです。1 台で済むなら、まず逐次版を計測してください。

---

## 障害が起きたとき

この設計には、参考元から引き継いだ限界があります。**ワーカーが途中で落ちると、そのファイルは再割り当てされず、サーバーは待ち続けます**。

実際に Python 版は、`temp` フォルダがないだけでこの状態になります。ワーカーが中間結果の保存に失敗して終了し、サーバーには何も伝わりません。Scala 版と Rust 版はフォルダを自動で作りますが、ワーカーが落ちたときの動作は同じです。

実用にするには、少なくとも次が必要です。

- 接続が切れたら、担当していたファイルを未処理に戻す
- 応答のないワーカーを、時間切れで見切る
- 同じファイルが 2 回処理されても、結果が変わらないようにする

---

## まとめ

- 通信ではデータそのものではなく場所を送り、Combine で量を減らす。
- TCP にはメッセージの境界がない。受信の組み立ては独立した部品にする。
- スケジューラから通信を切り離すと、状態遷移をそのままテストできる。
- 分散にはコストがかかる。1 台で足りる規模では、逐次版のほうが速いことが多い。

次の [Part IV](part-4.md) では、2 つの問題の結果をまとめて 3 言語を評価します。

---

## 参考コード

- [apps/python/Chapter 13/wordcount](https://github.com/k2works/grokking-concurrency-exercise/tree/main/apps/python/Chapter%2013/wordcount)
- [apps/scala の mapreduce](https://github.com/k2works/grokking-concurrency-exercise/tree/main/apps/scala/src/main/scala/concurrency/ch13/mapreduce)
- [apps/rust の ch13](https://github.com/k2works/grokking-concurrency-exercise/tree/main/apps/rust/src/ch13)

---

## 参考資料

- 『なっとく!並行処理プログラミング』13.4
- [MapReduce: Simplified Data Processing on Large Clusters](https://research.google/pubs/pub62/)
- [Python asyncio](https://docs.python.org/3/library/asyncio.html)
- [Tokio](https://tokio.rs/)
