//! Kodi JSON-RPC payloads and the HTTP request that sends them.
//!
//! Reference: <https://kodi.wiki/view/JSON-RPC_API/v8>

use anyhow::{Context, Result};
use rand::seq::IndexedRandom;
use serde::{Deserialize, Serialize};

/// A Kodi JSON-RPC request.
#[derive(Debug, PartialEq, Eq, Serialize)]
pub struct JsonRpc<P> {
    pub jsonrpc: &'static str,
    pub id: &'static str,
    pub method: &'static str,
    pub params: P,
}

#[derive(Debug, PartialEq, Eq, Serialize)]
pub struct JsonRpcParams {
    pub item: JsonRpcItem,
}

/// Kodi accepts either a file or a directory as the item to open.
#[derive(Debug, PartialEq, Eq, Serialize)]
#[serde(untagged)]
pub enum JsonRpcItem {
    Directory { directory: String, recursive: bool },
    File { file: String },
}

impl JsonRpcItem {
    fn directory(directory: &str) -> Self {
        Self::Directory {
            directory: directory.to_string(),
            recursive: true,
        }
    }

    fn file(file: &str) -> Self {
        Self::File {
            file: file.to_string(),
        }
    }
}

/// Builds the request for a single file.
pub fn player_open(url: &str) -> JsonRpc<JsonRpcParams> {
    JsonRpc {
        jsonrpc: "2.0",
        id: "1",
        method: "Player.Open",
        params: JsonRpcParams {
            item: JsonRpcItem::file(url),
        },
    }
}

/// Builds the request for a directory, which Kodi will play recursively.
pub fn player_open_directory(directory: &str) -> JsonRpc<JsonRpcParams> {
    JsonRpc {
        jsonrpc: "2.0",
        id: "1",
        method: "Player.Open",
        params: JsonRpcParams {
            item: JsonRpcItem::directory(directory),
        },
    }
}

/// Picks the request type based on the play URL, preserving the original
/// behavior: URLs ending in `/` are opened as a directory.
pub fn request_for(play_url: &str) -> JsonRpc<JsonRpcParams> {
    if play_url.ends_with('/') {
        player_open_directory(play_url)
    } else {
        player_open(play_url)
    }
}

/// A request without parameters. Serialized as `{}`, which Kodi expects for
/// methods such as `Player.GetActivePlayers`.
#[derive(Debug, PartialEq, Eq, Serialize)]
pub struct NoParams {}

/// Builds a `Player.GetActivePlayers` request.
fn get_active_players() -> JsonRpc<NoParams> {
    JsonRpc {
        jsonrpc: "2.0",
        id: "1",
        method: "Player.GetActivePlayers",
        params: NoParams {},
    }
}

/// One entry of Kodi's `Player.GetActivePlayers` reply.
#[derive(Debug, Deserialize)]
struct ActivePlayer {
    playerid: u32,
}

#[derive(Debug, Deserialize)]
struct JsonRpcResult<T> {
    result: T,
}

#[derive(Debug, PartialEq, Eq, Serialize)]
pub struct PlayerGoToParams {
    pub playerid: u32,
    pub to: &'static str,
}

/// Builds a `Player.GoTo` request that advances a playlist.
///
/// The player id is the id of the playlist that is currently playing: 0 for
/// audio, 1 for video and 2 for pictures. Kodi rejects the request with
/// `FailedToExecute` when the given player has no active playlist, so callers
/// should pass the id of an active player.
pub fn player_next(player_id: u32) -> JsonRpc<PlayerGoToParams> {
    JsonRpc {
        jsonrpc: "2.0",
        id: "1",
        method: "Player.GoTo",
        params: PlayerGoToParams {
            playerid: player_id,
            to: "next",
        },
    }
}

/// Chooses one URL at random, or `None` when the list is empty.
pub fn random_pick(items: &[String]) -> Option<&String> {
    items.choose(&mut rand::rng())
}

/// Sends a `Player.Open` request and logs Kodi's reply.
pub fn call_kodi(client: &reqwest::blocking::Client, kodi_url: &str, play_url: &str) -> Result<()> {
    post(client, kodi_url, &request_for(play_url))?;
    Ok(())
}

/// Asks Kodi to advance the playlist that is currently playing.
///
/// Returns `false` when nothing is playing, in which case there is no playlist
/// to advance and the caller can decide to start playback instead.
pub fn call_play_next(client: &reqwest::blocking::Client, kodi_url: &str) -> Result<bool> {
    let Some(player_id) = active_player(client, kodi_url)? else {
        println!("No active Kodi player to advance");
        return Ok(false);
    };

    post(client, kodi_url, &player_next(player_id))?;
    Ok(true)
}

/// Asks Kodi which player is active and returns its playlist id.
///
/// The active player can be the audio player (0) for a music directory or the
/// video player (1) for a video directory, so the id cannot be hardcoded.
fn active_player(client: &reqwest::blocking::Client, kodi_url: &str) -> Result<Option<u32>> {
    let body = post(client, kodi_url, &get_active_players())?;
    let response: JsonRpcResult<Vec<ActivePlayer>> = serde_json::from_str(&body)
        .with_context(|| format!("cannot parse the active players from Kodi's reply {body:?}"))?;

    Ok(response.result.first().map(|player| player.playerid))
}

/// Sends a JSON-RPC request and logs Kodi's reply.
///
/// The reply is printed with `Debug` formatting to keep the quoted/escaped log
/// format produced by the original Haskell `print` of a `ByteString`.
fn post<P: Serialize>(
    client: &reqwest::blocking::Client,
    kodi_url: &str,
    request: &JsonRpc<P>,
) -> Result<String> {
    let response = client
        .post(kodi_url)
        .json(request)
        .send()
        .with_context(|| format!("cannot send {} request to {kodi_url}", request.method))?;

    let body = response
        .text()
        .context("cannot read the response body from Kodi")?;

    println!("{body:?}");
    Ok(body)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn encodes_player_open_like_the_haskell_version() {
        let value = serde_json::to_value(player_open("url of file to play")).unwrap();

        assert_eq!(
            value,
            json!({
                "jsonrpc": "2.0",
                "id": "1",
                "method": "Player.Open",
                "params": {"item": {"file": "url of file to play"}}
            })
        );
    }

    #[test]
    fn encodes_player_open_directory_like_the_haskell_version() {
        let value =
            serde_json::to_value(player_open_directory("http://example.com/show/")).unwrap();

        assert_eq!(
            value,
            json!({
                "jsonrpc": "2.0",
                "id": "1",
                "method": "Player.Open",
                "params": {
                    "item": {
                        "directory": "http://example.com/show/",
                        "recursive": true
                    }
                }
            })
        );
    }

    #[test]
    fn encodes_play_next_like_kodi_expects() {
        let value = serde_json::to_value(player_next(1)).unwrap();

        assert_eq!(
            value,
            json!({
                "jsonrpc": "2.0",
                "id": "1",
                "method": "Player.GoTo",
                "params": {
                    "playerid": 1,
                    "to": "next"
                }
            })
        );
    }

    #[test]
    fn encodes_get_active_players_with_empty_params() {
        let value = serde_json::to_value(get_active_players()).unwrap();

        assert_eq!(
            value,
            json!({
                "jsonrpc": "2.0",
                "id": "1",
                "method": "Player.GetActivePlayers",
                "params": {}
            })
        );
    }

    #[test]
    fn picks_directory_only_for_urls_ending_in_a_slash() {
        assert_eq!(
            request_for("http://example.com/show/").params.item,
            JsonRpcItem::Directory {
                directory: "http://example.com/show/".to_string(),
                recursive: true,
            }
        );
        assert_eq!(
            request_for("http://example.com/movie.mkv").params.item,
            JsonRpcItem::File {
                file: "http://example.com/movie.mkv".to_string(),
            }
        );
    }

    #[test]
    fn random_pick_handles_empty_and_non_empty_lists() {
        assert_eq!(random_pick(&[]), None);

        let urls = vec!["a".to_string(), "b".to_string()];
        let picked = random_pick(&urls).expect("a non-empty list always yields a URL");
        assert!(urls.contains(picked));
    }
}
