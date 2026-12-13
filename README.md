rfid-kodi-control
======
I bought [a cheap RFID scanner](https://www.aliexpress.com/item/4000038621078.html) that presents itself as a USB HID device (keyboard)
when plugged in.

Then I wrote a small Rust program that will claim the keyboard (make sure no other applications get the read numbers) and then send a command to [Kodi](https://kodi.tv/) to start playing something
connected with the cards.

Now my son can easily pick which media he wants to play, without giving him access to the whole media library (aka, the remote control).

This is an AI assisted Rust port of the original hand-made Haskell implementation.

Installation
====
Step 1. Use udev to get a normal user direct access
-------
First we need to be able to access and _grab_ the device as a normal user. _Grabbing_ means that any
input the device gives goes only to the program we run and not a left open terminal or something like that.

Using `udevd` we change the owner of the input device to the user running this program (do not run this as root, be sensible). For me that user is `bram`.

I created a file called `/etc/udev/rules.d/99-reader.rules` and put in:

    SUBSYSTEM=="input", ACTION=="add", ATTRS{uniq}=="08FF20140315", OWNER="bram"

I got the `ATTRS{uniq}` part from, after plugging in the scanner and using `ls -alh /dev/input/by-id` to find out which `/dev/input/event...` the device was connect to.

Once you know that, you can get matching attributes for this udev rule by using `udevadm info -a /dev/input/event20` (replacing the `20` with the number you found out it was connected to when you plugged it in).

After creating the file, restart the `udev` daemon to make sure the configuration is picked up:

    sudo systemctl restart systemd-udevd

Step 2. Build the application
------------
The application is written in Rust and builds with Cargo. Install a recent stable
Rust toolchain using [rustup](https://rustup.rs/) (or your distribution's `rust`
package), then run:

    cargo build --release

The binary is written to `target/release/rfid-kodi-control`. See also [run.sh](run.sh), which
builds and runs the program.

Step 3. Configure the application
---------

Configuration is done using the `rfid-kodi.yaml`, you can start with `mv rfid-kodi-example.yaml rfid-kodi.yaml` to get a template, see [rfid-kodi-example.yaml](rfid-kodi-example.yaml).
Each card number maps to a list of options to play. Every time a card is scanned it will randomly select an element from the list.

If a card maps to a single directory (a URL ending in `/`), the first scan starts that directory in Kodi.
Scanning the same card again while it is the most recent card sends a `Player.GoTo` request with `next` to whichever player is active (audio or video),
so it skips to the next item in the directory. If playback has stopped, the directory is started again. Scanning another card resets this.

Step 4. Run the application
----------
Run the application with:

    ./target/release/rfid-kodi-control

At this point you should have a working scanner that sends a command to kodi using the information from the configuration file.

Development
-----------
Run the tests, formatter and linter with:

    cargo test
    cargo fmt
    cargo clippy

Roadmap
------
The application can use a lot of polishing, but I also have other projects to attend to so this will probably sit here till I need changes or somebody creates an issue or sends me a friendly email.

Side notes
-------

Max volume on boot:

    curl --user username:password --header ‘Content-Type: application/json’ -X POST --data-binary ‘{ “jsonrpc”: “2.0”, “method”:" Player.Open", “params”: { “item”: { “file”: “Music/Artist/music.mp3” }, “playerid”: 0 }, “id”: 1}’ ‘http://192.168.0.123:80/jsonrpc’

curl localhost:8001 http://192.168.15.117/jsonrpc?request={"jsonrpc":"2.0","id":1,"method":"Playlist.Add","params":{"volume":100}}
