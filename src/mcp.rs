//! # MCP command
//!
//! The `mcp` subcommand, a Model Context Protocol server over stdin and
//! stdout exposing the unified API as tools, one per leaf command.
//!
//! pimalaya-cli's [`mcp`] module answers the protocol and checks each call
//! against its tool's input schema; this one lists the tools and runs the
//! calls. A tool's input is its clap command's [`Grammar`], and a call
//! turns back into an argv parsed by that same command, so the CLI, the
//! [`crate::repl`] and MCP share one grammar. Each call runs with the
//! server's flags and prints into a [`CapturePrinter`], whose one JSON
//! value becomes the call's structured result; it builds its scope
//! afresh, as a REPL line does.
//!
//! [`mcp`]: pimalaya_cli::mcp

use std::{
    path::PathBuf,
    sync::atomic::{AtomicBool, Ordering},
};

use anyhow::{Result, anyhow};
use clap::{CommandFactory, Parser};
use pimalaya_cli::{
    mcp::{ServerInfo, ToolCall, ToolResult, grammar::Grammar, serve, tool_output_schema},
    printer::CapturePrinter,
};
use serde_json::{Value, json};

use crate::{
    backend::Backend,
    capability,
    cli::{UnfogCli, UnfogCommand, load_config},
    error::{self, ErrorCode},
    json_schema,
    shared::client::resolve_backend,
};

/// What the server tells the agent at initialization.
const INFO: ServerInfo = ServerInfo {
    name: "unfog",
    version: env!("CARGO_PKG_VERSION"),
    instructions: Some(INSTRUCTIONS),
};

/// How to use the tools, for the client to hand its model.
const INSTRUCTIONS: &str = "Reads, and when the server allows it changes, \
the tasks of every configured account, following the Getting Things Done \
method. gtd_inbox, gtd_next, gtd_waiting and gtd_someday list the views \
across every account, each task with a `shortId` every tool taking a task \
accepts, as it accepts a prefix of its UID; gtd_review walks the weekly \
review. task_list and tasklist_list read one account's tasklist; \
task_read gives a task's iCalendar beside its fields. gtd_capture adds a \
task to the Inbox from a text; gtd_clarify decides what one is, its \
outcome given as a flag (`next`, `waiting`, `someday`, `done`, `delete`), \
never asked interactively. task_add and task_update take the task as \
field arguments (`summary`, `due`, `category`) or as iCalendar text in \
`ical`, never as a path. task_start and task_stop keep the time spent on \
a task, task_status says what runs and worktime reports it. \
account_capability says what this account's backend serves; a tool it \
cannot serve is not listed. The tools that change the tasks are listed \
only when the server runs with --allow-write, and a write or a delete of \
a task naming an attendee (ATTENDEE), in the iCalendar given or in the \
one stored, is refused without --allow-send as well, since the server or \
a sync may notify them. A failed call answers isError with an \
unfog-error object, its `code` naming the failure when it has one. The \
views, gtd_review, worktime and task_status return an `errors` list \
beside their result, one entry per account they could not reach; a call \
whose `errors` is not empty answers isError with that result as its \
structured content.";

/// The unified API leaves exposed as tools, with what each may do.
///
/// A leaf missing here is not exposed, so a new command is listed only
/// once it is classified. `import` (reading a local 1.x store) is left
/// out, and so are the protocol commands.
const TOOLS: &[McpTool] = &[
    McpTool::read(&["account", "capability"]),
    McpTool::read(&["gtd", "inbox"]),
    McpTool::read(&["gtd", "next"]),
    McpTool::read(&["gtd", "waiting"]),
    McpTool::read(&["gtd", "someday"]),
    McpTool::read(&["gtd", "review"]),
    McpTool::write(&["gtd", "capture"], false),
    McpTool::write(&["gtd", "clarify"], true),
    McpTool::read(&["tasklist", "list"]),
    McpTool::write(&["tasklist", "create"], false),
    McpTool::write(&["tasklist", "update"], true),
    McpTool::write(&["tasklist", "delete"], true),
    McpTool::read(&["task", "list"]),
    McpTool::read(&["task", "read"]),
    McpTool::read(&["task", "status"]),
    McpTool::write(&["task", "add"], false),
    McpTool::write(&["task", "update"], true),
    McpTool::write(&["task", "done"], true),
    McpTool::write(&["task", "undone"], true),
    McpTool::write(&["task", "delete"], true),
    McpTool::write(&["task", "start"], false),
    McpTool::write(&["task", "stop"], false),
    McpTool::read(&["worktime"]),
];

/// The arguments no tool takes: the composer spawns an editor, which a
/// server has no terminal for.
const COMPOSER_ARGS: &[&str] = &["interactive", "composer"];

/// Whether local file paths given as command input are read as such.
static PATHS_CLOSED: AtomicBool = AtomicBool::new(false);

/// Whether a write may touch a task naming attendees.
static SENDING_CLOSED: AtomicBool = AtomicBool::new(false);

/// Start an MCP server over stdio for the configured accounts.
///
/// Each tool is a unified API command (`gtd_inbox`, `task_done`) run with
/// the server's account and `--backend`. Without flags only the tools
/// that read are listed, and a tool the account's backend does not serve
/// is never listed.
#[derive(Debug, Parser)]
pub struct McpCommand {
    /// List the tools that change the tasks and the tasklists too.
    #[arg(long)]
    pub allow_write: bool,
    /// Let the writes reach the people a task invites.
    ///
    /// Lets a write or a delete touch a task naming an attendee
    /// (`ATTENDEE`), whom the server or a sync may notify. A task an
    /// agent reads can tell it to change another, so it is never on by
    /// default.
    #[arg(long, requires = "allow_write")]
    pub allow_send: bool,
}

impl McpCommand {
    /// Serves JSON-RPC requests off stdin until EOF, answering each on
    /// stdout.
    pub fn execute(
        self,
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<()> {
        // NOTE: resolved once up front, so a missing configuration or
        // account fails the server rather than its first call, and the
        // tools listed are the ones the account's backend serves.
        let mut config = load_config(config_paths)?;
        let (_, account_config) =
            pimalaya_config::toml::TomlConfig::take_account(&mut config, account_name)?;
        let resolved = resolve_backend(&account_config, backend)
            .map_err(|left_out| error::backend_not_built(left_out, &account_config.backends()))?
            .map(|backend| backend.to_string());

        PATHS_CLOSED.store(true, Ordering::Relaxed);
        SENDING_CLOSED.store(!self.allow_send, Ordering::Relaxed);

        let tools = McpToolSpec::all(self.allow_write, resolved.as_deref());
        let definitions: Vec<Value> = tools.iter().map(|tool| tool.definition.clone()).collect();

        let server = McpServer {
            config_paths,
            account_name,
            backend,
            tools,
        };

        serve(&INFO, &definitions, |call| server.call(call))
    }
}

/// Whether a local file path given as command input must be taken as the
/// input itself, as it is inside an MCP server.
pub fn paths_closed() -> bool {
    PATHS_CLOSED.load(Ordering::Relaxed)
}

/// Whether a write must leave alone a task naming attendees, as it does
/// inside an MCP server without `--allow-send`.
pub fn sending_closed() -> bool {
    SENDING_CLOSED.load(Ordering::Relaxed)
}

/// A leaf as a tool, and what it may do.
struct McpTool {
    path: &'static [&'static str],
    read: bool,
    destructive: bool,
}

impl McpTool {
    const fn read(path: &'static [&'static str]) -> Self {
        Self {
            path,
            read: true,
            destructive: false,
        }
    }

    const fn write(path: &'static [&'static str], destructive: bool) -> Self {
        Self {
            path,
            read: false,
            destructive,
        }
    }

    /// The tool's name, its path joined by `_`.
    fn name(&self) -> String {
        self.path.join("_")
    }
}

/// A listed tool: its definition and the grammar a call maps onto.
struct McpToolSpec {
    grammar: Grammar,
    definition: Value,
}

impl McpToolSpec {
    /// The tools the gates allow, from the commands this build carries.
    ///
    /// With a backend, a tool it does not serve at all is left out, as
    /// the capability tables know without connecting.
    fn all(allow_write: bool, backend: Option<&str>) -> Vec<Self> {
        let mut cli = UnfogCli::command();
        cli.build();

        let schemas = json_schema::registry().schemas;
        let mut tools = Vec::new();

        for tool in TOOLS {
            if !tool.read && !allow_write {
                continue;
            }

            let served = match (backend, tool.path) {
                (Some(backend), [group, leaf]) => capability::serves(backend, group, leaf),
                _ => true,
            };

            if !served {
                continue;
            }

            let mut found = Some(&cli);
            for segment in tool.path {
                found = found.and_then(|cmd| cmd.find_subcommand(segment));
            }

            let Some(cmd) = found else {
                continue;
            };

            let grammar =
                Grammar::new(tool.path, cmd).retain(|name| !COMPOSER_ARGS.contains(&name));
            let input_schema = grammar.input_schema();

            let description = cmd
                .get_long_about()
                .or(cmd.get_about())
                .map(ToString::to_string)
                .unwrap_or_default();

            let mut definition = json!({
                "name": tool.name(),
                "description": description,
                "inputSchema": input_schema,
                "annotations": {
                    "readOnlyHint": tool.read,
                    "destructiveHint": tool.destructive,
                    "openWorldHint": false,
                },
            });

            let schema = schemas.get(&format!("unfog-{}", tool.path.join("-")));

            if let Some(schema) = schema.and_then(tool_output_schema) {
                definition["outputSchema"] = schema.clone();
            }

            tools.push(Self {
                grammar,
                definition,
            });
        }

        tools
    }
}

/// The server: the tools it lists and the flags their calls run with.
struct McpServer<'a> {
    config_paths: &'a [PathBuf],
    account_name: Option<&'a str>,
    backend: Backend,
    tools: Vec<McpToolSpec>,
}

impl McpServer<'_> {
    /// Runs a tool call, listed and holding only the arguments its tool
    /// declares, a failure being a result with `isError` rather than a
    /// protocol error, so the caller reads it.
    fn call(&self, call: &ToolCall) -> ToolResult {
        let Some(tool) = self
            .tools
            .iter()
            .find(|tool| tool.definition["name"] == *call.name)
        else {
            return ToolResult::error::<ErrorCode>(anyhow!("Unknown tool: {}", call.name));
        };

        let mut printer = CapturePrinter::default();

        let result = tool
            .grammar
            .argv(&call.arguments)
            .and_then(|argv| {
                McpLine::try_parse_from(argv).map_err(|err| tool.grammar.usage_error(&err))
            })
            .and_then(|line| {
                line.cmd.execute(
                    &mut printer,
                    self.config_paths,
                    self.account_name,
                    self.backend,
                )
            });

        ToolResult::printed::<ErrorCode>(printer, result)
    }
}

/// One tool call parsed back, the CLI grammar minus the binary name and the
/// global flags.
#[derive(Debug, Parser)]
#[command(no_binary_name = true)]
struct McpLine {
    #[command(subcommand)]
    cmd: UnfogCommand,
}

#[cfg(test)]
mod tests {
    use clap::CommandFactory;

    use crate::{cli::UnfogCli, mcp::*};

    /// The unified API leaves no tool exposes.
    const EXCLUDED: &[&[&str]] = &[&["import"]];

    /// Every leaf of the unified families is a tool or left out by name.
    #[test]
    fn every_unified_leaf_is_classified() {
        let mut cli = UnfogCli::command();
        cli.build();

        for group in ["gtd", "tasklist", "task"] {
            let group = cli.find_subcommand(group).unwrap();

            for leaf in group
                .get_subcommands()
                .filter(|leaf| leaf.get_name() != "help")
            {
                let path = [group.get_name(), leaf.get_name()];
                let classified =
                    TOOLS.iter().any(|tool| tool.path == path) || EXCLUDED.contains(&&path[..]);

                assert!(classified, "{path:?} is neither a tool nor excluded");
            }
        }

        for top in ["worktime", "import"] {
            let classified =
                TOOLS.iter().any(|tool| tool.path == [top]) || EXCLUDED.contains(&&[top][..]);
            assert!(classified, "{top} is neither a tool nor excluded");
        }
    }

    /// A tool whose verb the backend declares `none` is not listed: a
    /// pimdir store lists no tasklist write, a vdir home every one.
    #[test]
    fn the_tools_follow_the_capabilities() {
        let names = |backend| -> Vec<String> {
            let tools = McpToolSpec::all(true, Some(backend));
            let names = tools
                .iter()
                .map(|tool| tool.definition["name"].as_str().unwrap());
            names.map(ToOwned::to_owned).collect()
        };

        let pimdir = names("pimdir");
        let vdir = names("vdir");

        for write in ["tasklist_create", "tasklist_update", "tasklist_delete"] {
            assert!(!pimdir.iter().any(|name| name == write), "{pimdir:?}");
            assert!(vdir.iter().any(|name| name == write), "{vdir:?}");
        }
        assert!(pimdir.iter().any(|name| name == "task_add"), "{pimdir:?}");
    }

    #[test]
    fn the_instructions_name_existing_tools() {
        let words = INSTRUCTIONS
            .split(|c: char| !c.is_ascii_alphanumeric() && c != '_')
            .filter(|word| word.contains('_'));

        for word in words {
            let known = TOOLS.iter().any(|tool| word == tool.name());
            assert!(known, "{word}");
        }
    }
}
