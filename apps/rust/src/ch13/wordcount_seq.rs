//! Sequential word count over text files.

use std::collections::HashMap;
use std::fs;
use std::io;
use std::path::Path;

pub type Occurrences = HashMap<String, usize>;

/// Count the words of all files, one file after another.
pub fn word_count<P: AsRef<Path>>(files: &[P]) -> io::Result<Occurrences> {
    let mut counts = Occurrences::new();
    for file in files {
        for word in words(&read_latin1(file.as_ref())?) {
            *counts.entry(word).or_insert(0) += 1;
        }
    }
    Ok(counts)
}

/// Split a text into lower-case words.
///
/// Python's `\W+` keeps every numeric character, such as `¾`, inside a word.
/// `char::is_alphanumeric` does too, while `\W` of the `regex` crate does not.
pub fn words(text: &str) -> impl Iterator<Item = String> + '_ {
    text.split(|c: char| !c.is_alphanumeric() && c != '_')
        .filter(|word| !word.is_empty())
        .map(str::to_lowercase)
}

/// Read a file as ISO-8859-1, where each byte is the code point of a character.
pub fn read_latin1(path: &Path) -> io::Result<String> {
    Ok(fs::read(path)?.into_iter().map(char::from).collect())
}

/// List the `.txt` files of a directory in name order.
pub fn text_files(dir: &Path) -> io::Result<Vec<String>> {
    let mut files = Vec::new();
    for entry in fs::read_dir(dir)? {
        let path = entry?.path();
        if path.extension().is_some_and(|ext| ext == "txt") {
            files.push(path.to_string_lossy().into_owned());
        }
    }
    files.sort();
    Ok(files)
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    /// The book's sample files, shared with the Python version.
    pub(crate) fn sample_files() -> Vec<String> {
        let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../python/Chapter 13/wordcount/input_files");
        text_files(&dir).unwrap()
    }

    /// Compare with the result of the Python version for the sample files.
    pub(crate) fn assert_matches_python(counts: &Occurrences) {
        assert_eq!(counts.len(), 25_146);
        assert_eq!(counts.values().sum::<usize>(), 541_818);
        assert_eq!(counts["the"], 21_877);
        assert_eq!(counts["of"], 14_271);
        assert_eq!(counts["to"], 12_158);
    }

    #[test]
    fn splits_words_like_python() {
        let result: Vec<String> = words("99 Little_bugs, in THE\u{a0}code... â¾x").collect();
        assert_eq!(result, ["99", "little_bugs", "in", "the", "code", "â¾x"]);
    }

    #[test]
    fn counts_sample_files_like_python() {
        assert_matches_python(&word_count(&sample_files()).unwrap());
    }

    #[test]
    fn reports_missing_files() {
        assert!(word_count(&["no-such-file.txt"]).is_err());
    }
}
