//! Grabbing the RFID reader and turning its key events into card numbers.
//! Meant for readers that turn up as USB HID input devices. Search for
//! 125KHz 13.56MHz RFID Reader USB Proximity Sensor Smart Card Reader No Drive

use evdev::{Device, EventSummary, InputEvent, KeyCode};
use std::collections::VecDeque;
use std::io;

/// Source of kernel input events. This is a trait so the line-collection logic
/// can be tested without a real input device.
pub trait EventSource {
    fn next_event(&mut self) -> io::Result<InputEvent>;
}

/// An opened and exclusively grabbed evdev device.
///
/// The kernel releases the grab when the file descriptor is closed, but the
/// explicit `Drop` implementation mirrors the `finally ... ungrabDevice` of the
/// Haskell version.
pub struct RfidReader {
    device: Device,
    pending: VecDeque<InputEvent>,
}

impl RfidReader {
    pub fn open(path: &str) -> io::Result<Self> {
        let mut device = Device::open(path)?;
        device.grab()?;
        Ok(Self {
            device,
            pending: VecDeque::new(),
        })
    }
}

impl EventSource for RfidReader {
    fn next_event(&mut self) -> io::Result<InputEvent> {
        loop {
            if let Some(event) = self.pending.pop_front() {
                return Ok(event);
            }

            // `fetch_events` returns a batch of events tied to one kernel read.
            // Move the whole batch into our queue instead of dropping it after
            // the first event: dropping the iterator discards the rest of the
            // batch, which could lose key presses.
            let events: Vec<InputEvent> = self.device.fetch_events()?.collect();
            self.pending.extend(events);
        }
    }
}

impl Drop for RfidReader {
    fn drop(&mut self) {
        let _ = self.device.ungrab();
    }
}

/// Maps a key to the character the old Haskell `represent` function produced.
///
/// Keys that are not digits get `?`, matching the original behavior.
pub fn represent(key: KeyCode) -> &'static str {
    match key {
        KeyCode::KEY_1 => "1",
        KeyCode::KEY_2 => "2",
        KeyCode::KEY_3 => "3",
        KeyCode::KEY_4 => "4",
        KeyCode::KEY_5 => "5",
        KeyCode::KEY_6 => "6",
        KeyCode::KEY_7 => "7",
        KeyCode::KEY_8 => "8",
        KeyCode::KEY_9 => "9",
        KeyCode::KEY_0 => "0",
        _ => "?",
    }
}

/// Blocks until a key is pressed, ignoring releases and non-key events.
fn next_key<S: EventSource + ?Sized>(source: &mut S) -> io::Result<KeyCode> {
    loop {
        // Key value 1 is "pressed" (0 is released, 2 is auto-repeat).
        if let EventSummary::Key(_, key, 1) = source.next_event()?.destructure() {
            return Ok(key);
        }
    }
}

/// Collects one card number, terminated by Enter.
pub fn collect_line<S: EventSource + ?Sized>(source: &mut S) -> io::Result<String> {
    let mut buffer = String::new();

    loop {
        let key = next_key(source)?;
        if key == KeyCode::KEY_ENTER {
            return Ok(buffer);
        }
        buffer.push_str(represent(key));
    }
}

/// Reads card numbers forever and passes each one to `handler`.
///
/// One raw event is discarded before each line is collected. The Haskell
/// implementation did the same (`event <- nextEvent device` without using the
/// result), which normally consumes the Enter key release left over from the
/// previous scan. It is preserved here to keep behavior identical.
pub fn run<S, F, E>(source: &mut S, mut handler: F) -> Result<(), E>
where
    S: EventSource + ?Sized,
    F: FnMut(&str) -> Result<(), E>,
    E: From<io::Error>,
{
    loop {
        source.next_event()?;
        let line = collect_line(source)?;
        handler(&line)?;
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use evdev::{EventType, SynchronizationCode};

    struct FakeSource {
        events: VecDeque<InputEvent>,
    }

    impl FakeSource {
        fn new(events: Vec<InputEvent>) -> Self {
            Self {
                events: events.into(),
            }
        }
    }

    impl EventSource for FakeSource {
        fn next_event(&mut self) -> io::Result<InputEvent> {
            self.events
                .pop_front()
                .ok_or_else(|| io::Error::new(io::ErrorKind::UnexpectedEof, "no more fake events"))
        }
    }

    fn key(key: KeyCode) -> InputEvent {
        InputEvent::new(EventType::KEY.0, key.0, 1)
    }

    fn release(key: KeyCode) -> InputEvent {
        InputEvent::new(EventType::KEY.0, key.0, 0)
    }

    fn sync() -> InputEvent {
        InputEvent::new(
            EventType::SYNCHRONIZATION.0,
            SynchronizationCode::SYN_REPORT.0,
            0,
        )
    }

    #[test]
    fn represents_digits_and_unknown_keys() {
        assert_eq!(represent(KeyCode::KEY_0), "0");
        assert_eq!(represent(KeyCode::KEY_1), "1");
        assert_eq!(represent(KeyCode::KEY_9), "9");
        assert_eq!(represent(KeyCode::KEY_A), "?");
    }

    #[test]
    fn collects_digits_until_enter_ignoring_releases_and_sync() {
        let mut source = FakeSource::new(vec![
            sync(),
            key(KeyCode::KEY_0),
            release(KeyCode::KEY_0),
            sync(),
            key(KeyCode::KEY_6),
            release(KeyCode::KEY_6),
            sync(),
            key(KeyCode::KEY_ENTER),
        ]);

        assert_eq!(collect_line(&mut source).unwrap(), "06");
    }

    #[test]
    fn maps_unknown_keys_to_a_question_mark() {
        let mut source = FakeSource::new(vec![key(KeyCode::KEY_A), key(KeyCode::KEY_ENTER)]);

        assert_eq!(collect_line(&mut source).unwrap(), "?");
    }

    #[test]
    fn stops_at_enter_and_leaves_following_events_for_the_next_line() {
        let mut source = FakeSource::new(vec![
            key(KeyCode::KEY_ENTER),
            key(KeyCode::KEY_7),
            key(KeyCode::KEY_ENTER),
        ]);

        assert_eq!(collect_line(&mut source).unwrap(), "");
        assert_eq!(collect_line(&mut source).unwrap(), "7");
    }

    #[derive(Debug, PartialEq, Eq)]
    struct Stop;

    impl From<io::Error> for Stop {
        fn from(_: io::Error) -> Self {
            Self
        }
    }

    #[test]
    fn run_discards_one_event_before_each_line_like_the_haskell_version() {
        let mut source = FakeSource::new(vec![
            key(KeyCode::KEY_9), // discarded before the first line
            key(KeyCode::KEY_1),
            key(KeyCode::KEY_ENTER),
            key(KeyCode::KEY_2), // discarded before the second line
            key(KeyCode::KEY_3),
            key(KeyCode::KEY_ENTER),
        ]);
        let mut lines = Vec::new();

        let result: Result<(), Stop> = run(&mut source, |line| {
            lines.push(line.to_string());
            if lines.len() == 2 {
                Err(Stop)
            } else {
                Ok(())
            }
        });

        assert_eq!(result, Err(Stop));
        assert_eq!(lines, vec!["1", "3"]);
    }
}
