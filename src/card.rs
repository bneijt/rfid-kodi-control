//! Tracking of repeated card scans.
//!
//! A card that maps to a single directory can be used as a "next" button:
//! start the directory on the first scan, then advance the playlist when the
//! same card is scanned again.

/// Remembers the most recent single-directory card that was started.
#[derive(Debug, Default)]
pub struct CardTracker {
    last_single_directory: Option<String>,
}

impl CardTracker {
    /// Records a scan and reports whether it should advance the playlist
    /// instead of opening the card's URL again.
    ///
    /// This is true only when the card maps to exactly one URL, that URL is a
    /// directory (ends in `/`), and the same card was the last
    /// single-directory card scanned.
    pub fn should_play_next(&mut self, card: &str, urls: &[String]) -> bool {
        let single_directory = urls.len() == 1 && urls[0].ends_with('/');
        let play_next = single_directory && self.last_single_directory.as_deref() == Some(card);

        self.last_single_directory = single_directory.then(|| card.to_owned());
        play_next
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn urls(entries: &[&str]) -> Vec<String> {
        entries.iter().map(|entry| entry.to_string()).collect()
    }

    #[test]
    fn first_scan_opens_and_second_scan_advances_the_same_directory() {
        let mut tracker = CardTracker::default();
        let directory = urls(&["http://example.com/series/"]);

        assert!(!tracker.should_play_next("42", &directory));
        assert!(tracker.should_play_next("42", &directory));
    }

    #[test]
    fn repeated_scans_keep_advancing_the_directory() {
        let mut tracker = CardTracker::default();
        let directory = urls(&["http://example.com/series/"]);

        assert!(!tracker.should_play_next("42", &directory));
        assert!(tracker.should_play_next("42", &directory));
        assert!(tracker.should_play_next("42", &directory));
    }

    #[test]
    fn cards_with_multiple_entries_never_advance() {
        let mut tracker = CardTracker::default();
        let choices = urls(&["http://example.com/one/", "http://example.com/two/"]);

        assert!(!tracker.should_play_next("42", &choices));
        assert!(!tracker.should_play_next("42", &choices));
    }

    #[test]
    fn a_single_file_entry_never_advances() {
        let mut tracker = CardTracker::default();
        let file = urls(&["http://example.com/movie.mkv"]);

        assert!(!tracker.should_play_next("42", &file));
        assert!(!tracker.should_play_next("42", &file));
    }

    #[test]
    fn scanning_another_card_restarts_the_directory() {
        let mut tracker = CardTracker::default();
        let series = urls(&["http://example.com/series/"]);
        let other_series = urls(&["http://example.com/other-series/"]);

        assert!(!tracker.should_play_next("42", &series));
        assert!(!tracker.should_play_next("7", &other_series));
        assert!(!tracker.should_play_next("42", &series));
        assert!(tracker.should_play_next("42", &series));
    }

    #[test]
    fn a_file_card_resets_the_directory_state() {
        let mut tracker = CardTracker::default();
        let series = urls(&["http://example.com/series/"]);
        let movie = urls(&["http://example.com/movie.mkv"]);

        assert!(!tracker.should_play_next("42", &series));
        assert!(!tracker.should_play_next("7", &movie));
        assert!(!tracker.should_play_next("42", &series));
    }
}
