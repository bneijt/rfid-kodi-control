use rfid_kodi_control::kodi;
use std::io::{Read, Write};
use std::net::{SocketAddr, TcpListener, TcpStream};
use std::thread::JoinHandle;

fn find_header_end(data: &[u8]) -> Option<usize> {
    data.windows(4).position(|window| window == b"\r\n\r\n")
}

/// Reads a complete HTTP/1.1 request, including its body, from `stream`.
fn read_http_request(stream: &mut TcpStream) -> String {
    let mut data = Vec::new();
    let mut buffer = [0u8; 1024];
    let mut request_len = None;

    loop {
        let read = stream.read(&mut buffer).unwrap();
        if read == 0 {
            break;
        }
        data.extend_from_slice(&buffer[..read]);

        if request_len.is_none() {
            if let Some(header_end) = find_header_end(&data) {
                let headers = String::from_utf8_lossy(&data[..header_end]);
                let content_length = headers
                    .lines()
                    .find_map(|line| {
                        let (name, value) = line.split_once(':')?;
                        if name.eq_ignore_ascii_case("content-length") {
                            value.trim().parse::<usize>().ok()
                        } else {
                            None
                        }
                    })
                    .unwrap_or(0);
                request_len = Some(header_end + 4 + content_length);
            }
        }

        if request_len.is_some_and(|len| data.len() >= len) {
            break;
        }
    }

    String::from_utf8(data).unwrap()
}

/// Starts a server that accepts one HTTP request per response body, answers
/// each with the given JSON body and returns the requests it received.
fn serve_requests(responses: Vec<&'static str>) -> (SocketAddr, JoinHandle<Vec<String>>) {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let address = listener.local_addr().unwrap();

    let server = std::thread::spawn(move || {
        let mut requests = Vec::new();
        for response in responses {
            let (mut stream, _) = listener.accept().unwrap();
            requests.push(read_http_request(&mut stream));
            write!(
                stream,
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{}",
                response.len(),
                response
            )
            .unwrap();
            stream.flush().unwrap();
        }
        requests
    });

    (address, server)
}

/// Starts a server that accepts one request and answers `{}`.
fn serve_one_request() -> (SocketAddr, JoinHandle<Vec<String>>) {
    serve_requests(vec!["{}"])
}

fn client() -> reqwest::blocking::Client {
    reqwest::blocking::Client::builder()
        .no_proxy()
        .build()
        .unwrap()
}

fn parse_request(request: &str) -> (&str, serde_json::Value) {
    let (headers, body) = request.split_once("\r\n\r\n").unwrap();
    (headers, serde_json::from_str(body).unwrap())
}

#[test]
fn sends_player_open_request_to_kodi() {
    let (address, server) = serve_one_request();
    let kodi_url = format!("http://{address}/jsonrpc");

    kodi::call_kodi(&client(), &kodi_url, "http://example.com/movie.mkv").unwrap();

    let requests = server.join().unwrap();
    let (headers, body) = parse_request(&requests[0]);
    assert!(headers.starts_with("POST /jsonrpc HTTP/1.1"), "{headers}");
    assert_eq!(body["jsonrpc"], "2.0");
    assert_eq!(body["id"], "1");
    assert_eq!(body["method"], "Player.Open");
    assert_eq!(
        body["params"]["item"]["file"],
        "http://example.com/movie.mkv"
    );
}

#[test]
fn sends_play_next_to_the_active_audio_player() {
    let (address, server) = serve_requests(vec![
        r#"{"id":1,"jsonrpc":"2.0","result":[{"playerid":0,"type":"audio","playertype":"internal"}]}"#,
        r#"{"id":1,"jsonrpc":"2.0","result":"OK"}"#,
    ]);
    let kodi_url = format!("http://{address}/jsonrpc");

    assert!(kodi::call_play_next(&client(), &kodi_url).unwrap());

    let requests = server.join().unwrap();
    assert_eq!(requests.len(), 2);

    let (_, active) = parse_request(&requests[0]);
    assert_eq!(active["method"], "Player.GetActivePlayers");
    assert_eq!(active["params"], serde_json::json!({}));

    let (headers, body) = parse_request(&requests[1]);
    assert!(headers.starts_with("POST /jsonrpc HTTP/1.1"), "{headers}");
    assert_eq!(body["jsonrpc"], "2.0");
    assert_eq!(body["id"], "1");
    assert_eq!(body["method"], "Player.GoTo");
    assert_eq!(body["params"]["playerid"], 0);
    assert_eq!(body["params"]["to"], "next");
}

#[test]
fn sends_play_next_to_the_active_video_player() {
    let (address, server) = serve_requests(vec![
        r#"{"id":1,"jsonrpc":"2.0","result":[{"playerid":1,"type":"video","playertype":"internal"}]}"#,
        r#"{"id":1,"jsonrpc":"2.0","result":"OK"}"#,
    ]);
    let kodi_url = format!("http://{address}/jsonrpc");

    assert!(kodi::call_play_next(&client(), &kodi_url).unwrap());

    let requests = server.join().unwrap();
    let (_, body) = parse_request(&requests[1]);
    assert_eq!(body["method"], "Player.GoTo");
    assert_eq!(body["params"]["playerid"], 1);
}

#[test]
fn does_not_advance_when_no_player_is_active() {
    let (address, server) = serve_requests(vec![r#"{"id":1,"jsonrpc":"2.0","result":[]}"#]);
    let kodi_url = format!("http://{address}/jsonrpc");

    assert!(!kodi::call_play_next(&client(), &kodi_url).unwrap());

    let requests = server.join().unwrap();
    assert_eq!(requests.len(), 1);
    let (_, body) = parse_request(&requests[0]);
    assert_eq!(body["method"], "Player.GetActivePlayers");
}
