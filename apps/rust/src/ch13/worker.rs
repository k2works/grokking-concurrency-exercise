//! The worker: runs map and reduce tasks for the server.

use super::protocol::{Command, FrameBuffer, MapResults, Reply};
use super::wordcount_seq::{read_latin1, words, Occurrences};
use std::collections::HashMap;
use std::fs;
use std::io::{self, Read, Write};
use std::net::TcpStream;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};

static NEXT_FILE: AtomicUsize = AtomicUsize::new(0);

pub struct Worker {
    temp_dir: PathBuf,
    result_file: PathBuf,
}

impl Worker {
    pub fn new(temp_dir: PathBuf, result_file: PathBuf) -> Self {
        Worker {
            temp_dir,
            result_file,
        }
    }

    /// Execute the commands of the server until it says disconnect.
    pub fn run(&self, mut stream: TcpStream) -> io::Result<()> {
        fs::create_dir_all(&self.temp_dir)?;
        let mut frames = FrameBuffer::default();
        let mut chunk = [0; 4096];
        loop {
            let received = stream.read(&mut chunk)?;
            if received == 0 {
                return Err(io::ErrorKind::UnexpectedEof.into());
            }
            frames.push(&chunk[..received]);
            while let Some(frame) = frames.next_frame() {
                let reply = match Command::decode(&frame)? {
                    Command::Map { id, file } => self.handle_map(id, &file)?,
                    Command::Reduce(files) => self.handle_reduce(&files)?,
                    Command::Disconnect => return Ok(()),
                };
                stream.write_all(&reply.encode())?;
            }
        }
    }

    fn handle_map(&self, id: usize, file: &str) -> io::Result<Reply> {
        let results = combine_fn(map_fn(&read_latin1(Path::new(file))?));
        let name = format!(
            "{}-{}.json",
            std::process::id(),
            NEXT_FILE.fetch_add(1, Ordering::Relaxed)
        );
        // Absolute, because the reduce task can run in another directory.
        let temp_file = std::path::absolute(self.temp_dir.join(name))?;
        write_occurrences(&temp_file, &results)?;
        Ok(Reply::MapDone {
            id,
            file: temp_file.to_string_lossy().into_owned(),
        })
    }

    fn handle_reduce(&self, files: &MapResults) -> io::Result<Reply> {
        write_occurrences(&self.result_file, &reduce_fn(files)?)?;
        Ok(Reply::ReduceDone {
            file: self.result_file.to_string_lossy().into_owned(),
        })
    }
}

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

pub fn read_occurrences(file: &Path) -> io::Result<Occurrences> {
    Ok(serde_json::from_slice(&fs::read(file)?)?)
}

fn write_occurrences(file: &Path, results: &Occurrences) -> io::Result<()> {
    fs::write(file, serde_json::to_vec(results)?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn maps_and_combines_one_text() {
        let mapped = map_fn("99 little bugs in the code, 127 LITTLE bugs");
        assert_eq!(mapped["little"], [1, 1]);
        let combined = combine_fn(mapped);
        assert_eq!(combined["little"], 2);
        assert_eq!(combined["bugs"], 2);
        assert_eq!(combined["code"], 1);
        assert_eq!(combined.len(), 7);
    }
}
