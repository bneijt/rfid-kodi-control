//! Loading of the `rfid-kodi.yaml` configuration file.

use anyhow::{Context, Result};
use serde::Deserialize;
use std::collections::BTreeMap;
use std::path::Path;

/// Card number to the list of URLs that can be played for that card.
pub type Actions = BTreeMap<String, Vec<String>>;

#[derive(Debug, Deserialize)]
pub struct Configuration {
    pub device: String,
    pub kodi: String,
    pub actions: Actions,
}

impl Configuration {
    /// Reads the configuration from `path`.
    ///
    /// As in the original Haskell version, unknown fields are ignored, while
    /// missing or mistyped fields are an error.
    pub fn load(path: impl AsRef<Path>) -> Result<Self> {
        let path = path.as_ref();
        let file = std::fs::File::open(path)
            .with_context(|| format!("cannot open configuration file {}", path.display()))?;
        let configuration = serde_yaml_ng::from_reader(file)
            .with_context(|| format!("cannot parse configuration file {}", path.display()))?;
        Ok(configuration)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_the_example_configuration() {
        let configuration: Configuration =
            serde_yaml_ng::from_str(include_str!("../rfid-kodi-example.yaml"))
                .expect("example configuration should parse");

        assert_eq!(configuration.kodi, "http://127.0.0.1:8080/jsonrpc");
        assert!(configuration.device.contains("08FF20140315"));
        assert_eq!(configuration.actions.len(), 2);
        assert_eq!(
            configuration.actions["0607824780"],
            vec!["http://gw.ipfs.video/ipfs/QmawxGDUERBSJpyosS4KqiDCHSBwPihoGuDLw8bYrE2u6f"]
        );
    }

    #[test]
    fn rejects_a_configuration_without_actions() {
        let error = serde_yaml_ng::from_str::<Configuration>(
            "device: /dev/input/event0\nkodi: http://127.0.0.1:8080/jsonrpc\n",
        )
        .expect_err("actions is required");

        assert!(error.to_string().contains("actions"), "{error}");
    }
}
