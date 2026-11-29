//! # MCP
//!
//! The built binary's `mcp` server over a vdir home: the tools it lists
//! under each gate, a call's structured result, and the guards a call
//! meets inside it: no stdin, no local path, no write reaching an
//! attendee without `--allow-send`.

#![cfg(feature = "vdir")]

use std::{
    fs,
    io::Write,
    path::Path,
    process::{Command, Stdio},
};

use serde_json::{Value, json};
use tempfile::TempDir;

/// A task inviting `bob@example.org`.
const INVITE: &str = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\nBEGIN:VTODO\r\n\
    UID:invite-1\r\nDTSTAMP:20261001T080000Z\r\nSUMMARY:Meet Bob\r\n\
    ATTENDEE:mailto:bob@example.org\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";

/// A home holding the tasklist `tasks`, the account's default, with the
/// task `INVITE` stored in it.
fn home() -> TempDir {
    let home = TempDir::new().unwrap();
    let tasks = home.path().join("vdir").join("tasks");
    fs::create_dir_all(&tasks).unwrap();
    fs::write(tasks.join("invite-1.ics"), INVITE).unwrap();

    let config = format!(
        "[accounts.a]\ndefault = true\nvdir.root = \"{}\"\ntasklist.default = \"tasks\"\n",
        home.path().join("vdir").display()
    );
    fs::write(home.path().join("config.toml"), config).unwrap();
    home
}

/// Runs the server with `flags` over `home`, sends it `requests` one per
/// line after `initialize`, and answers its responses by request id.
fn serve(home: &Path, flags: &[&str], requests: &[Value]) -> Vec<Value> {
    let mut child = Command::new(env!("CARGO_BIN_EXE_unfog"))
        .arg("-c")
        .arg(home.join("config.toml"))
        .arg("mcp")
        .args(flags)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();

    let initialize = json!({
        "jsonrpc": "2.0", "id": 0, "method": "initialize",
        "params": {"protocolVersion": "2025-06-18", "capabilities": {}, "clientInfo": {"name": "t", "version": "0"}},
    });

    let mut stdin = child.stdin.take().unwrap();
    for (id, request) in [initialize].iter().chain(requests).enumerate() {
        let mut request = request.clone();
        request["jsonrpc"] = json!("2.0");
        request["id"] = json!(id);
        writeln!(stdin, "{request}").unwrap();
    }
    drop(stdin);

    let output = child.wait_with_output().unwrap();
    let stdout = String::from_utf8(output.stdout).unwrap();
    assert!(
        output.status.success(),
        "{stdout}{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let responses: Vec<Value> = stdout
        .lines()
        .map(|line| serde_json::from_str(line).unwrap())
        .collect();
    assert_eq!(responses.len(), requests.len() + 1, "{stdout}");
    responses
}

fn list() -> Value {
    json!({"method": "tools/list"})
}

fn call(name: &str, arguments: Value) -> Value {
    json!({"method": "tools/call", "params": {"name": name, "arguments": arguments}})
}

fn names(listed: &Value) -> Vec<String> {
    let tools = listed["result"]["tools"].as_array().unwrap();
    tools
        .iter()
        .map(|tool| tool["name"].as_str().unwrap().to_owned())
        .collect()
}

/// The code of a call's failure, `null` for a call that did not fail.
fn code(response: &Value) -> Value {
    let result = &response["result"];
    if result["isError"] != true {
        return Value::Null;
    }
    let text = result["content"][0]["text"].as_str().unwrap();
    serde_json::from_str::<Value>(text).unwrap()["code"].clone()
}

/// The server names unfog, lists the reading tools alone without flags,
/// and the writes under `--allow-write`, each with its hints.
#[test]
fn the_writes_are_listed_under_allow_write_alone() {
    let home = home();

    let read = serve(home.path(), &[], &[list()]);
    assert_eq!(read[0]["result"]["serverInfo"]["name"], "unfog");
    assert!(read[0]["result"]["instructions"].is_string());
    let listed = names(&read[1]);
    assert!(listed.contains(&"gtd_inbox".to_owned()), "{listed:?}");
    assert!(!listed.contains(&"task_add".to_owned()), "{listed:?}");
    assert!(!listed.iter().any(|name| name == "import"), "{listed:?}");

    let write = serve(home.path(), &["--allow-write"], &[list()]);
    let tools = write[1]["result"]["tools"].as_array().unwrap();
    let tool = |name: &str| tools.iter().find(|tool| tool["name"] == name).unwrap();
    assert_eq!(tool("gtd_inbox")["annotations"]["readOnlyHint"], true);
    assert_eq!(tool("task_add")["annotations"]["readOnlyHint"], false);
    assert_eq!(tool("task_delete")["annotations"]["destructiveHint"], true);
    let properties = &tool("task_add")["inputSchema"]["properties"];
    assert!(properties.get("summary").is_some(), "{properties}");
    assert!(properties.get("interactive").is_none(), "{properties}");
}

/// A call returns the command's payload as its structured content.
#[test]
fn a_call_returns_the_commands_payload() {
    let home = home();
    let calls = [
        call("task_add", json!({"summary": "Call Ann"})),
        call("task_list", json!({})),
    ];
    let responses = serve(home.path(), &["--allow-write"], &calls);

    let added = &responses[1]["result"]["structuredContent"];
    assert_eq!(added["queued"], false, "{added}");
    let listed = &responses[2]["result"]["structuredContent"]["tasks"];
    let summaries: Vec<&str> = listed
        .as_array()
        .unwrap()
        .iter()
        .map(|task| task["summary"].as_str().unwrap())
        .collect();
    assert!(summaries.contains(&"Call Ann"), "{summaries:?}");
}

/// Without `--allow-send`, a task naming an attendee is neither written
/// nor deleted, read from the source given or from the one stored.
#[test]
fn a_write_reaching_an_attendee_needs_allow_send() {
    let home = home();
    let other = INVITE.replace("invite-1", "invite-2");
    let calls = [
        call("task_add", json!({"ical": other})),
        call("task_delete", json!({"task": "invite-1"})),
        call("task_done", json!({"task": "invite-1"})),
    ];
    let responses = serve(home.path(), &["--allow-write"], &calls);

    for response in &responses[1..] {
        assert_eq!(code(response), "sending-closed", "{response}");
    }
    let stored = home.path().join("vdir/tasks");
    assert_eq!(fs::read_dir(&stored).unwrap().count(), 1);
    assert_eq!(
        fs::read_to_string(stored.join("invite-1.ics")).unwrap(),
        INVITE
    );

    let sent = serve(
        home.path(),
        &["--allow-write", "--allow-send"],
        &[call("task_delete", json!({"task": "invite-1"}))],
    );
    assert_eq!(code(&sent[1]), Value::Null, "{}", sent[1]);
    assert!(!stored.join("invite-1.ics").exists());
}

/// Inside the server a source is text, a local path no way in and `-` no
/// way to stdin, and the interactive clarification is refused.
#[test]
fn a_call_reads_no_local_file_nor_stdin() {
    let home = home();
    let path = home.path().join("vdir/tasks/invite-1.ics");
    let calls = [
        call("task_add", json!({"ical": path.to_str().unwrap()})),
        call("task_add", json!({"ical": "-"})),
        call("gtd_clarify", json!({"task": "invite-1"})),
    ];
    let responses = serve(home.path(), &["--allow-write", "--allow-send"], &calls);

    assert_eq!(responses[1]["result"]["isError"], true, "{}", responses[1]);
    let text = responses[1]["result"]["content"][0]["text"]
        .as_str()
        .unwrap();
    assert!(text.contains("neither a readable file"), "{text}");
    assert_eq!(code(&responses[2]), "stdin-taken", "{}", responses[2]);
    assert_eq!(code(&responses[3]), "stdin-taken", "{}", responses[3]);
}

/// An argument the tool does not declare is refused before it runs.
#[test]
fn an_unknown_argument_is_refused() {
    let home = home();
    let responses = serve(home.path(), &[], &[call("task_list", json!({"nope": 1}))]);
    assert_eq!(code(&responses[1]), "usage-invalid", "{}", responses[1]);
}
