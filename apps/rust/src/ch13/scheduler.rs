//! The central scheduler: decides which task a worker gets next.
//!
//! It does no I/O, so it can be tested without a network.

use super::protocol::{Command, MapResults};
use std::collections::{HashSet, VecDeque};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum State {
    Start,
    Mapping,
    Reducing,
    Finished,
}

#[derive(Debug)]
pub struct Scheduler {
    state: State,
    waiting: VecDeque<(usize, String)>,
    working: HashSet<usize>,
    map_results: MapResults,
}

impl Scheduler {
    pub fn new(files: Vec<String>) -> Self {
        Scheduler {
            state: State::Start,
            waiting: files.into_iter().enumerate().collect(),
            working: HashSet::new(),
            map_results: MapResults::new(),
        }
    }

    pub fn state(&self) -> State {
        self.state
    }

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

    /// Record the intermediate file of a map task. Unknown ids are ignored.
    pub fn map_done(&mut self, id: usize, file: String) {
        if self.working.remove(&id) {
            self.map_results.insert(id, file);
        }
    }

    pub fn reduce_done(&mut self) {
        if self.state == State::Reducing {
            self.state = State::Finished;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn map(id: usize, file: &str) -> Command {
        Command::Map {
            id,
            file: file.to_string(),
        }
    }

    #[test]
    fn walks_through_all_states() {
        let mut scheduler = Scheduler::new(vec!["a".to_string(), "b".to_string()]);
        assert_eq!(scheduler.state(), State::Start);

        assert_eq!(scheduler.next_task(), map(0, "a"));
        assert_eq!(scheduler.state(), State::Mapping);
        assert_eq!(scheduler.next_task(), map(1, "b"));

        scheduler.map_done(1, "b.json".to_string());
        assert_eq!(scheduler.next_task(), Command::Disconnect);
        assert_eq!(scheduler.state(), State::Mapping);

        scheduler.map_done(0, "a.json".to_string());
        let results = MapResults::from([(0, "a.json".to_string()), (1, "b.json".to_string())]);
        assert_eq!(scheduler.next_task(), Command::Reduce(results));
        assert_eq!(scheduler.state(), State::Reducing);

        scheduler.reduce_done();
        assert_eq!(scheduler.state(), State::Finished);
        assert_eq!(scheduler.next_task(), Command::Disconnect);
    }

    #[test]
    fn assigns_the_reduce_task_only_once() {
        let mut scheduler = Scheduler::new(vec![]);
        assert_eq!(scheduler.next_task(), Command::Reduce(MapResults::new()));
        assert_eq!(scheduler.next_task(), Command::Disconnect);
    }

    #[test]
    fn ignores_results_that_were_not_asked_for() {
        let mut scheduler = Scheduler::new(vec!["a".to_string()]);
        scheduler.next_task();
        scheduler.map_done(9, "x.json".to_string());
        scheduler.reduce_done();
        assert_eq!(scheduler.state(), State::Mapping);
        assert_eq!(scheduler.next_task(), Command::Disconnect);
    }
}
