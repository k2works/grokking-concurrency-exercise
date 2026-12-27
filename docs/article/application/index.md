---
title: 並行処理アプリケーションを作成する
description: Python・Scala・Rust で並行処理アプリケーションを設計・実装・評価する
published: true
date: 2026-12-27T07:00:00.000Z
tags: concurrency, foster, matrix, mapreduce, python, scala, rust
editor: markdown
dateCreated: 2026-12-27T07:00:00.000Z
---

# 並行処理アプリケーションを作成する

## 概要

並行処理の部品（スレッド、プール、ロック、イベントループ）を知っていても、それをどう組み合わせてアプリケーションにするかは別の問題です。本記事では、2 つの問題を設計から実装、計測、評価まで通して解きます。同じ設計を **Python・Scala・Rust** で実装し、言語の違いがどこに現れるかを確かめます。

- **行列の乗算**: 1 台のコンピュータのコアを使い切る、計算が中心の問題
- **分散ワードカウント**: サーバーと複数のワーカーが通信しながら進める、分散処理の問題

この記事だけで読み終えられます。必要な用語はその都度説明します。

---

## 対象読者

- スレッドやプロセスの基本を知っていて、設計の進め方を学びたい方
- 並行処理の言語選びで、根拠のある比較を見たい方
- Python のサンプルを Scala や Rust に移植するときの注意点を知りたい方

---

## 目次

| Part | トピック | 内容 |
|------|----------|------|
| [Part I](part-1.md) | 並行処理アプリケーションの設計 | Foster の方法論の 4 ステップ |
| [Part II](part-2.md) | 行列の乗算 | 行ごとの並列化、粒度と損益分岐点 |
| [Part III](part-3.md) | 分散ワードカウント | プロトコル、スケジューラ、サーバー、ワーカー |
| [Part IV](part-4.md) | 総合評価 | 計測結果、採点、レーダーチャート |

---

## 環境設定

| 言語 | 計測に使ったバージョン | 主なライブラリ |
|------|------------------------|----------------|
| Python | 3.13.18 | 標準ライブラリのみ |
| Scala | 3.3.1（OpenJDK 21） | scala-parallel-collections、upickle |
| Rust | 1.100.1 | Rayon、Tokio、serde_json |

### プロジェクト構成

```
apps/
├── python/
│   ├── Chapter 13/
│   │   ├── matmul/       # 行列の乗算
│   │   └── wordcount/    # 分散ワードカウント
│   └── bench/ch13/       # 計測プログラムと結果
├── scala/src/main/scala/concurrency/ch13/
│   ├── matmul/
│   └── mapreduce/
└── rust/src/
    ├── ch13/
    └── bin/              # サーバー、ワーカー、計測プログラム
```

Python のコードは、書籍『なっとく!並行処理プログラミング』の[サンプルコード](https://github.com/k2works/grokking_concurrency)（Apache License 2.0）です。Scala と Rust のコードは、これを移植したものです。

### テストの実行

```bash
cd apps/scala && sbt test
cd apps/rust && cargo test
```

---

## 関連記事

並行処理の個々の部品は、次の記事で扱っています。

- [多言語統合解説](../all/index.md)
- [Python](../python/index.md) / [Scala](../scala/index.md) / [Rust](../rust/index.md)

---

## 参考資料

- 『なっとく!並行処理プログラミング』第 13 章
- [Grokking Concurrency](https://www.manning.com/books/grokking-concurrency) - 原著
- [Designing and Building Parallel Programs](https://www.mcs.anl.gov/~itf/dbpp/) - Ian Foster
