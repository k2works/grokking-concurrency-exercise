//! Messages between the server and the workers.
//!
//! The wire format is the one of the Python version: `command:json` or
//! `command`, followed by `EOF`. A file path that contains `EOF` is therefore
//! not supported.

use serde_json::{json, Value};
use std::collections::BTreeMap;
use std::fmt;

pub const ADDRESS: &str = "127.0.0.1:12345";
const END_MSG: &[u8] = b"EOF";

/// Intermediate files by the id of the input file they were made from.
pub type MapResults = BTreeMap<usize, String>;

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

/// A message that does not follow the protocol.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProtocolError(String);

impl fmt::Display for ProtocolError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Unknown message received: {}", self.0)
    }
}

impl std::error::Error for ProtocolError {}

impl From<ProtocolError> for std::io::Error {
    fn from(error: ProtocolError) -> Self {
        std::io::Error::new(std::io::ErrorKind::InvalidData, error)
    }
}

impl Command {
    pub fn encode(&self) -> Vec<u8> {
        match self {
            Command::Map { id, file } => encode("map", Some(json!([id, file]))),
            Command::Reduce(files) => encode("reduce", Some(json!(files))),
            Command::Disconnect => encode("disconnect", None),
        }
    }

    pub fn decode(frame: &[u8]) -> Result<Self, ProtocolError> {
        let command = match split(frame) {
            ("map", Some(data)) => file_with_id(&data).map(|(id, file)| Command::Map { id, file }),
            ("reduce", Some(data)) => serde_json::from_value(data).ok().map(Command::Reduce),
            ("disconnect", None) => Some(Command::Disconnect),
            _ => None,
        };
        command.ok_or_else(|| unknown(frame))
    }
}

impl Reply {
    pub fn encode(&self) -> Vec<u8> {
        match self {
            Reply::MapDone { id, file } => encode("mapdone", Some(json!([id, file]))),
            Reply::ReduceDone { file } => encode("reducedone", Some(json!(["0", file]))),
        }
    }

    pub fn decode(frame: &[u8]) -> Result<Self, ProtocolError> {
        let reply = match split(frame) {
            ("mapdone", Some(data)) => {
                file_with_id(&data).map(|(id, file)| Reply::MapDone { id, file })
            }
            ("reducedone", Some(data)) => data[1].as_str().map(|file| Reply::ReduceDone {
                file: file.to_string(),
            }),
            _ => None,
        };
        reply.ok_or_else(|| unknown(frame))
    }
}

/// Collects received bytes and cuts them into messages.
///
/// TCP is a byte stream: one read can return a part of a message or several
/// messages at once.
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

fn encode(command: &str, data: Option<Value>) -> Vec<u8> {
    let mut message = command.as_bytes().to_vec();
    if let Some(data) = data {
        message.push(b':');
        message.extend_from_slice(data.to_string().as_bytes());
    }
    message.extend_from_slice(END_MSG);
    message
}

fn split(frame: &[u8]) -> (&str, Option<Value>) {
    let Ok(text) = std::str::from_utf8(frame) else {
        return ("", None);
    };
    match text.split_once(':') {
        Some((command, data)) => (command, serde_json::from_str(data).ok()),
        None => (text, None),
    }
}

fn file_with_id(data: &Value) -> Option<(usize, String)> {
    let id = usize::try_from(data[0].as_u64()?).ok()?;
    Some((id, data[1].as_str()?.to_string()))
}

fn unknown(frame: &[u8]) -> ProtocolError {
    ProtocolError(String::from_utf8_lossy(frame).into_owned())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn map_command() -> Command {
        Command::Map {
            id: 1,
            file: "é.txt".to_string(),
        }
    }

    #[test]
    fn uses_the_wire_format_of_the_python_version() {
        let map = Command::Map {
            id: 0,
            file: "a.txt".to_string(),
        };
        assert_eq!(map.encode(), br#"map:[0,"a.txt"]EOF"#);
        let reduce = Command::Reduce(MapResults::from([(0, "x.json".to_string())]));
        assert_eq!(reduce.encode(), br#"reduce:{"0":"x.json"}EOF"#);
        assert_eq!(Command::Disconnect.encode(), b"disconnectEOF");
        let done = Reply::ReduceDone {
            file: "result.json".to_string(),
        };
        assert_eq!(done.encode(), br#"reducedone:["0","result.json"]EOF"#);
    }

    #[test]
    fn decodes_what_it_encodes() {
        let decode = |bytes: Vec<u8>| {
            let mut buffer = FrameBuffer::default();
            buffer.push(&bytes);
            buffer.next_frame().unwrap()
        };
        for command in [
            map_command(),
            Command::Reduce(MapResults::from([
                (0, "x".to_string()),
                (12, "y".to_string()),
            ])),
            Command::Reduce(MapResults::new()),
            Command::Disconnect,
        ] {
            assert_eq!(Command::decode(&decode(command.encode())), Ok(command));
        }
        for reply in [
            Reply::MapDone {
                id: 3,
                file: "x.json".to_string(),
            },
            Reply::ReduceDone {
                file: "result.json".to_string(),
            },
        ] {
            assert_eq!(Reply::decode(&decode(reply.encode())), Ok(reply));
        }
    }

    #[test]
    fn joins_a_message_that_arrives_byte_by_byte() {
        let mut buffer = FrameBuffer::default();
        let message = map_command().encode();
        let (last, rest) = message.split_last().unwrap();
        for byte in rest {
            buffer.push(&[*byte]);
            assert_eq!(buffer.next_frame(), None);
        }
        buffer.push(&[*last]);
        assert_eq!(
            Command::decode(&buffer.next_frame().unwrap()),
            Ok(map_command())
        );
    }

    #[test]
    fn separates_messages_that_arrive_together() {
        let mut buffer = FrameBuffer::default();
        buffer.push(&[map_command().encode(), Command::Disconnect.encode()].concat());
        assert_eq!(
            Command::decode(&buffer.next_frame().unwrap()),
            Ok(map_command())
        );
        assert_eq!(
            Command::decode(&buffer.next_frame().unwrap()),
            Ok(Command::Disconnect)
        );
        assert_eq!(buffer.next_frame(), None);
    }

    #[test]
    fn rejects_unknown_messages() {
        for frame in [&b"dance"[..], b"map:[", b"map:[\"x\", 1]", b"map", b"\xff"] {
            assert!(Command::decode(frame).is_err());
            assert!(Reply::decode(frame).is_err());
        }
    }
}
