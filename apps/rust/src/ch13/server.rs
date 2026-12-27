//! The server: hands the tasks of the scheduler to the connected workers.

use super::protocol::{FrameBuffer, Reply};
use super::scheduler::{Scheduler, State};
use std::io;
use std::sync::{Arc, Mutex};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::{TcpListener, TcpStream};
use tokio::task::JoinSet;

/// Serve workers until the reduce task is done.
///
/// A task of a worker that fails is not assigned again, as in the Python
/// version, so the server then keeps waiting.
pub async fn serve(listener: TcpListener, files: Vec<String>) -> io::Result<()> {
    let scheduler = Arc::new(Mutex::new(Scheduler::new(files)));
    let mut workers = JoinSet::new();
    loop {
        tokio::select! {
            connection = listener.accept() => {
                let (stream, _) = connection?;
                let scheduler = Arc::clone(&scheduler);
                workers.spawn(async move { handle_worker(stream, &scheduler).await });
            }
            Some(worker) = workers.join_next() => {
                match worker.map_err(io::Error::other)? {
                    Ok(State::Finished) => break,
                    Ok(_) => {}
                    Err(error) => eprintln!("Lost a worker: {error}"),
                }
            }
        }
    }
    // The other workers may still be reading their disconnect command.
    workers.join_all().await;
    Ok(())
}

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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ch13::wordcount_seq::tests::{assert_matches_python, sample_files};
    use crate::ch13::wordcount_seq::word_count;
    use crate::ch13::worker::{read_occurrences, Worker};
    use std::thread;

    #[tokio::test(flavor = "multi_thread")]
    async fn three_workers_count_like_the_sequential_version() {
        let dir = std::env::temp_dir().join(format!("ch13-rust-{}", std::process::id()));
        let result_file = dir.join("result.json");
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let address = listener.local_addr().unwrap();

        // Connected before the server starts, so that no worker comes too late.
        let workers: Vec<_> = (0..3)
            .map(|_| {
                let worker = Worker::new(dir.join("temp"), result_file.clone());
                let stream = std::net::TcpStream::connect(address).unwrap();
                thread::spawn(move || worker.run(stream))
            })
            .collect();
        serve(listener, sample_files()).await.unwrap();
        for worker in workers {
            worker.join().unwrap().unwrap();
        }

        let counts = read_occurrences(&result_file).unwrap();
        assert_matches_python(&counts);
        assert_eq!(counts, word_count(&sample_files()).unwrap());
        std::fs::remove_dir_all(dir).unwrap();
    }
}
