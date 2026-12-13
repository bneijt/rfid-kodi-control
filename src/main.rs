use anyhow::{Context, Result};
use rfid_kodi_control::{card::CardTracker, config::Configuration, kodi, reader};

fn main() -> Result<()> {
    let configuration = Configuration::load("rfid-kodi.yaml")?;

    println!(
        "Loaded {} actions from configuration",
        configuration.actions.len()
    );

    let client = reqwest::blocking::Client::new();
    let mut device = reader::RfidReader::open(&configuration.device)
        .with_context(|| format!("cannot open and grab device {}", configuration.device))?;
    let mut cards = CardTracker::default();

    reader::run(&mut device, |action_name| {
        let Some(play_urls) = configuration.actions.get(action_name) else {
            println!("Action not found in configuration: {action_name}");
            return Ok(());
        };

        if cards.should_play_next(action_name, play_urls) {
            println!("{action_name} -> next");
            if kodi::call_play_next(&client, &configuration.kodi)? {
                return Ok(());
            }
            // Nothing is playing anymore, so fall through and start the
            // directory again instead of trying to advance a stopped playlist.
        }

        let play_url = kodi::random_pick(play_urls)
            .with_context(|| format!("action {action_name:?} has no play URLs configured"))?;

        println!("{action_name} -> {play_url}");
        kodi::call_kodi(&client, &configuration.kodi, play_url)
    })
}
