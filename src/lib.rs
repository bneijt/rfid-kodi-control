//! RFID reader to Kodi bridge.
//!
//! The program grabs a USB HID RFID reader, collects the digits it types until
//! Enter is pressed, and asks Kodi to play a URL associated with that card in
//! `rfid-kodi.yaml`.

pub mod card;
pub mod config;
pub mod kodi;
pub mod reader;
