#!/bin/bash
set -e
cargo build --release
exec ./target/release/rfid-kodi-control
