# Print an optspec for argparse to handle cmd's options that are independent of any subcommand.
function __fish_atuin_global_optspecs
    string join \n h/help V/version
end

function __fish_atuin_needs_command
    # Figure out if the current invocation already has a command.
    set -l cmd (commandline -opc)
    set -e cmd[1]
    argparse -s (__fish_atuin_global_optspecs) -- $cmd 2>/dev/null
    or return
    if set -q argv[1]
        # Also print the command, so this can be used to figure out what it is.
        echo $argv[1]
        return 1
    end
    return 0
end

function __fish_atuin_using_subcommand
    set -l cmd (__fish_atuin_needs_command)
    test -z "$cmd"
    and return 1
    contains -- $cmd[1] $argv
end

complete -c atuin -n __fish_atuin_needs_command -s h -l help -d 'Print help'
complete -c atuin -n __fish_atuin_needs_command -s V -l version -d 'Print version'
complete -c atuin -n __fish_atuin_needs_command -f -a search -d 'Interactive history search'
complete -c atuin -n __fish_atuin_needs_command -f -a output -d 'Work with captured command output'
complete -c atuin -n __fish_atuin_needs_command -f -a desktop-capture -d 'Control desktop capture and read what it stored'
complete -c atuin -n __fish_atuin_needs_command -f -a stats -d 'Calculate statistics for your history'
complete -c atuin -n __fish_atuin_needs_command -f -a sync -d 'Sync with the configured server'
complete -c atuin -n __fish_atuin_needs_command -f -a login -d 'Login to the configured server'
complete -c atuin -n __fish_atuin_needs_command -f -a logout -d 'Log out'
complete -c atuin -n __fish_atuin_needs_command -f -a register -d 'Register with the configured server'
complete -c atuin -n __fish_atuin_needs_command -f -a key -d 'Print the encryption key for transfer to another machine'
complete -c atuin -n __fish_atuin_needs_command -f -a status -d 'Display the sync status'
complete -c atuin -n __fish_atuin_needs_command -f -a account -d 'Manage your sync account'
complete -c atuin -n __fish_atuin_needs_command -f -a history -d 'Manipulate shell history'
complete -c atuin -n __fish_atuin_needs_command -f -a setup -d 'Setup Atuin features'
complete -c atuin -n __fish_atuin_needs_command -f -a init -d 'Print Atuin\'s shell init script'
complete -c atuin -n __fish_atuin_needs_command -f -a import -d 'Import shell history from file'
complete -c atuin -n __fish_atuin_needs_command -f -a doctor -d 'Run the doctor to check for common issues'
complete -c atuin -n __fish_atuin_needs_command -f -a update -d 'Update atuin to the latest version on your release channel'
complete -c atuin -n __fish_atuin_needs_command -f -a kv -d 'Get or set small key-value pairs'
complete -c atuin -n __fish_atuin_needs_command -f -a store -d 'Manage the atuin data store'
complete -c atuin -n __fish_atuin_needs_command -f -a dotfiles -d 'List legacy synced dotfiles data'
complete -c atuin -n __fish_atuin_needs_command -f -a scripts -d 'Manage your scripts with Atuin'
complete -c atuin -n __fish_atuin_needs_command -f -a hook -d 'Record the commands an AI agent runs, from its hooks'
complete -c atuin -n __fish_atuin_needs_command -f -a ai -d '`atuin threads`, as it was called before, and what old shell init scripts call'
complete -c atuin -n __fish_atuin_needs_command -f -a threads -d 'Search, read and resume your coding agents\' captured threads'
complete -c atuin -n __fish_atuin_needs_command -f -a hub -d 'Manage who can open your threads on Atuin Hub'
complete -c atuin -n __fish_atuin_needs_command -f -a resume -d 'Pick a captured coding-agent thread and resume it (short for `atuin threads resume`)'
complete -c atuin -n __fish_atuin_needs_command -f -a mcp -d 'Start an MCP server exposing history search to AI tools (stdio)'
complete -c atuin -n __fish_atuin_needs_command -f -a interrupt -d 'Control daemon-native background interrupts across AI coding agents'
complete -c atuin -n __fish_atuin_needs_command -f -a wrapped -d 'Watch a fun, year-in-review film of your commands and agent threads, or pipe it for a text card'
complete -c atuin -n __fish_atuin_needs_command -f -a trick-or-treat -d 'Dig a forgotten command, or a ghost, out of your history'
complete -c atuin -n __fish_atuin_needs_command -f -a default-config -d 'Print the default atuin configuration (config.toml)'
complete -c atuin -n __fish_atuin_needs_command -f -a config -d 'Get, set, or print values in your atuin config file'
complete -c atuin -n __fish_atuin_needs_command -f -a workspace -d 'Set up the .atuin.lua config file of a project'
complete -c atuin -n __fish_atuin_needs_command -f -a info -d 'Information about Atuin data locations and ENV vars'
complete -c atuin -n __fish_atuin_needs_command -f -a daemon -d 'Manage the background daemon'
complete -c atuin -n __fish_atuin_needs_command -f -a __internal -d 'Internal subcommands, not for direct use by users'
complete -c atuin -n __fish_atuin_needs_command -f -a __internal_ -d 'We want to exclude the `__internal` subcommand from Clap\'s `infer_subcommands`; otherwise, a user could access it simply by typing `atuin _`. However, Clap has no way to disable `infer_subcommands` for a single command. As a workaround, we define a dummy command with the same name but with an extra understore, which forces `__internal` to be typed out in entirety, since any prefix of the name would be ambiguous'
complete -c atuin -n __fish_atuin_needs_command -f -a pty-proxy -d 'PTY proxy for atuin'
complete -c atuin -n __fish_atuin_needs_command -f -a uuid -d 'Generate a UUID'
complete -c atuin -n __fish_atuin_needs_command -f -a gen-reference
complete -c atuin -n __fish_atuin_needs_command -f -a wrapped-gfx -d '`atuin wrapped-gfx`: the shader side-car. `atuin wrapped` runs atuin itself with [`atuin_wrapped_film::COMMAND`]'
complete -c atuin -n __fish_atuin_needs_command -f -a contributors -d 'List the people who have contributed to Atuin'
complete -c atuin -n __fish_atuin_needs_command -f -a gen-completions -d 'Generate shell completions'
complete -c atuin -n __fish_atuin_needs_command -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand search" -s c -l cwd -d 'Filter search result by directory' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l exclude-cwd -d 'Exclude directory from results' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -s e -l exit -d 'Filter by exit code; repeat to include any of the given codes' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l exclude-exit -d 'Exclude results with this exit code; repeat to exclude multiple codes' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -s b -l before -d 'Only include results added before this date' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l after -d 'Only include results after this date; see `--before` for how it is interpreted' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l limit -d 'How many entries to return at most' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l offset -d 'Offset from the start of the results' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l filter-mode -d 'Allow overriding filter mode over config' -r -f -a "global\t''
host\t''
session\t''
directory\t''
workspace\t''
session-preload\t''"
complete -c atuin -n "__fish_atuin_using_subcommand search" -l search-mode -d 'Allow overriding search mode over config' -r -f -a "prefix\t''
fulltext\t''
fuzzy\t''
daemon-fuzzy\t''"
complete -c atuin -n "__fish_atuin_using_subcommand search" -l keymap-mode -d 'Notify the keymap at the shell\'s side' -r -f -a "emacs\t''
vim-normal\t''
vim-insert\t''
auto\t''"
complete -c atuin -n "__fish_atuin_using_subcommand search" -l timezone -l tz -d 'Timezone to display command times in and to interpret `--before`/`--after` in, instead of the configured default.' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -s f -l format -d 'Available variables: {command}, {directory}, {duration}, {user}, {host}, {time}, {exit} and {relativetime}' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l style -d 'Print each entry as JSON, with all of its fields' -r -f -a "json\t'A single JSON array of history entries'
ndjson\t'Newline-delimited JSON: one history entry per line'"
complete -c atuin -n "__fish_atuin_using_subcommand search" -l inline-height -d 'Set the maximum number of lines Atuin\'s interface should take up' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l author -d 'Filter by author. Supports $all-user (non-agents), $all-agent, or literal names' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l result-file -d 'File name to write the result to (hidden from help as this is meant to be used from a script)' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -l shell -d 'Filter by the shell that was used to run the command' -r
complete -c atuin -n "__fish_atuin_using_subcommand search" -s i -l interactive -d 'Open interactive search UI'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l shell-up-key-binding -d 'Marker argument used to inform atuin that it was invoked from a shell up-key binding (hidden from help to avoid confusion)'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l human -d 'Use human-readable formatting for time'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l cmd-only -d 'Show only the text of the command'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l print0 -d 'Terminate the output with a null, for better multiline support'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l delete -d 'Delete anything matching this query. Will not print out the match'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l delete-it-all -d 'Delete EVERYTHING!'
complete -c atuin -n "__fish_atuin_using_subcommand search" -s r -l reverse -d 'Reverse the order of results, oldest first'
complete -c atuin -n "__fish_atuin_using_subcommand search" -l include-duplicates -d 'Include duplicate commands in the output (non-interactive only)'
complete -c atuin -n "__fish_atuin_using_subcommand search" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand output; and not __fish_seen_subcommand_from search help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand output; and not __fish_seen_subcommand_from search help" -f -a search -d 'Full-text search over captured command output'
complete -c atuin -n "__fish_atuin_using_subcommand output; and not __fish_seen_subcommand_from search help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand output; and __fish_seen_subcommand_from search" -l limit -d 'Maximum number of matches to return' -r
complete -c atuin -n "__fish_atuin_using_subcommand output; and __fish_seen_subcommand_from search" -s C -l context -d 'Show only the matching lines, with this many lines of context on either side; without it, each match\'s whole output' -r
complete -c atuin -n "__fish_atuin_using_subcommand output; and __fish_seen_subcommand_from search" -l style -d 'How matches are rendered' -r -f -a "auto\t''
plain\t''
pretty\t''
json\t'A single JSON array of match objects'
ndjson\t'Newline-delimited JSON: one match object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand output; and __fish_seen_subcommand_from search" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand output; and __fish_seen_subcommand_from help" -f -a search -d 'Full-text search over captured command output'
complete -c atuin -n "__fish_atuin_using_subcommand output; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a status -d 'Show whether desktop capture is running, and how much it stored'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a stop -d 'Stop desktop capture until `atuin desktop-capture start`'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a start -d 'Resume desktop capture after `atuin desktop-capture stop`'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a log -d 'List the most recent segments, with their ids'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a search -d 'Search the text, applications, and titles of captured windows and notifications'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a delete -d 'Delete the captured windows and notifications of an application, of a time range, with one id, or all of them'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a show -d 'Print the text of a snapshot, of a segment\'s latest snapshot, or of a notification'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a snapshots -d 'List every snapshot of a segment, with the ids that `show` takes'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a stats -d 'Show the store\'s totals, and each application\'s segments of the last 24 hours'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a apps -d 'List the running applications that expose readable content, and add them to the apps setting'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a login -d 'Starts capture at the start of a session. Each login file that setup writes runs this command'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a doctor -d 'List the running applications and what each one exposes'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and not __fish_seen_subcommand_from status stop start log search delete show snapshots stats apps login doctor help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from status" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from stop" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from start" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from log" -l limit -d 'The maximum number of segments to list' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from log" -l kind -d 'Only the segments of these kinds, separated by commas' -r -f -a "active\t''
dialog\t''
background\t''
notification\t''"
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from log" -l style -d 'How to print the listing' -r -f -a "table\t'A table with a header, for reading'
json\t'A JSON array of the entries, with their exact times'
ndjson\t'One JSON object per entry, on a line of its own'"
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from log" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -l app -d 'Only the windows and notifications of this application, ignoring case' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -l kind -d 'Only the segments of these kinds, separated by commas' -r -f -a "active\t''
dialog\t''
background\t''
notification\t''"
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -l after -d 'Only windows that were open after this time and notifications that arrived after this time: an RFC 3339 time, a duration back from now, or a day. For example, "2h", "1d 12h", "today", "yesterday", or "3 days ago". A day means the start of that day' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -l before -d 'Only windows that were open before this time and notifications that arrived before this time, in the same forms as `--after`. A day means the start of that day, so "today" excludes today' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -l limit -d 'The maximum number of windows and notifications to list, up to 100' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -l style -d 'How to print the hits' -r -f -a "auto\t''
plain\t''
pretty\t''
json\t'A JSON array of the hits'
ndjson\t'One JSON object per hit, on a line of its own'"
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from search" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -l app -d 'Delete only the windows and notifications of this application, ignoring case' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -l after -d 'Delete only the windows that were open after this time, and the notifications that arrived after it: an RFC 3339 time, a duration back from now, or a day. For example, "2h", "1d 12h", "today", "yesterday", or "3 days ago". A day means the start of that day' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -l before -d 'Delete only the windows that were open before this time, and the notifications that arrived before it, in the forms of `--after`. A day means the start of that day, so "today" leaves out today' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -l id -d 'Delete the segment with this id, as `log` lists it, or the whole segment containing a snapshot id from `search` or `snapshots`' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -l all -d 'Delete everything that desktop capture stored'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -l yes -d 'Delete without asking'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from delete" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from show" -l snapshot -d 'Print this snapshot of the segment instead' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from show" -l first -d 'Print the segment\'s first snapshot instead'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from show" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from snapshots" -l style -d 'How to print the listing' -r -f -a "table\t'A table with a header, for reading'
json\t'A JSON array of the entries, with their exact times'
ndjson\t'One JSON object per entry, on a line of its own'"
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from snapshots" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from stats" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from apps" -l write -d 'Add the applications to the configuration\'s list without asking. This flag refuses to replace `apps = "all"`'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from apps" -l no-write -d 'Print the apps setting without writing it into the configuration'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from apps" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from login" -l shell -d 'Print the session\'s variables in the syntax of this shell' -r -f -a "sh\t''
fish\t''
nu\t''"
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from login" -l in-desktop-session -d 'Say that this runs inside a desktop session that exists now, so that a running daemon tries to capture at once. The autostart entry that setup writes passes this flag'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from login" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from doctor" -l outline -d 'Print the role tree of this application\'s windows instead, without any text' -r
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from doctor" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a status -d 'Show whether desktop capture is running, and how much it stored'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a stop -d 'Stop desktop capture until `atuin desktop-capture start`'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a start -d 'Resume desktop capture after `atuin desktop-capture stop`'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a log -d 'List the most recent segments, with their ids'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a search -d 'Search the text, applications, and titles of captured windows and notifications'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a delete -d 'Delete the captured windows and notifications of an application, of a time range, with one id, or all of them'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a show -d 'Print the text of a snapshot, of a segment\'s latest snapshot, or of a notification'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a snapshots -d 'List every snapshot of a segment, with the ids that `show` takes'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a stats -d 'Show the store\'s totals, and each application\'s segments of the last 24 hours'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a apps -d 'List the running applications that expose readable content, and add them to the apps setting'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a login -d 'Starts capture at the start of a session. Each login file that setup writes runs this command'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a doctor -d 'List the running applications and what each one exposes'
complete -c atuin -n "__fish_atuin_using_subcommand desktop-capture; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand stats" -s c -l count -d 'How many top commands to list' -r
complete -c atuin -n "__fish_atuin_using_subcommand stats" -s n -l ngram-size -d 'The number of consecutive commands to consider' -r
complete -c atuin -n "__fish_atuin_using_subcommand stats" -l filter-mode -d 'Filter commands by scope [global, host, session, directory, workspace]' -r -f -a "global\t''
host\t''
session\t''
directory\t''
workspace\t''
session-preload\t''"
complete -c atuin -n "__fish_atuin_using_subcommand stats" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand sync" -s f -l force -d 'Force re-download everything'
complete -c atuin -n "__fish_atuin_using_subcommand sync" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand login" -s u -l username -r
complete -c atuin -n "__fish_atuin_using_subcommand login" -s p -l password -d 'Your password, or `-` to read it from stdin. Falls back to `ATUIN_PASSWORD`, then a prompt' -r
complete -c atuin -n "__fish_atuin_using_subcommand login" -s k -l key -d 'The encryption key for your account. Falls back to `ATUIN_ENCRYPTION_KEY`, then a prompt' -r
complete -c atuin -n "__fish_atuin_using_subcommand login" -s t -l totp-code -d 'The two-factor authentication code for your account, if any' -r
complete -c atuin -n "__fish_atuin_using_subcommand login" -l reset-store -d 'Delete all of your synced data and start over with this machine\'s key. Use this only if you\'ve completely lost your key and can\'t recover it from any machine'
complete -c atuin -n "__fish_atuin_using_subcommand login" -l from-registration
complete -c atuin -n "__fish_atuin_using_subcommand login" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand logout" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand register" -s u -l username -r
complete -c atuin -n "__fish_atuin_using_subcommand register" -s p -l password -d 'Your password, or `-` to read it from stdin. Falls back to `ATUIN_PASSWORD`, then a prompt' -r
complete -c atuin -n "__fish_atuin_using_subcommand register" -s e -l email -r
complete -c atuin -n "__fish_atuin_using_subcommand register" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand key" -l base64 -d 'Switch to base64 output of the key'
complete -c atuin -n "__fish_atuin_using_subcommand key" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand status" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a login -d 'Login to the configured server'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a register -d 'Register a new account'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a logout -d 'Log out'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a delete -d 'Delete your account, and all synced data'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a change-password -d 'Change your password'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a link -d 'Link your CLI sync account to your Hub account'
complete -c atuin -n "__fish_atuin_using_subcommand account; and not __fish_seen_subcommand_from login register logout delete change-password link help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -s u -l username -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -s p -l password -d 'Your password, or `-` to read it from stdin. Falls back to `ATUIN_PASSWORD`, then a prompt' -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -s k -l key -d 'The encryption key for your account. Falls back to `ATUIN_ENCRYPTION_KEY`, then a prompt' -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -s t -l totp-code -d 'The two-factor authentication code for your account, if any' -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -l reset-store -d 'Delete all of your synced data and start over with this machine\'s key. Use this only if you\'ve completely lost your key and can\'t recover it from any machine'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -l from-registration
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from login" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from register" -s u -l username -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from register" -s p -l password -d 'Your password, or `-` to read it from stdin. Falls back to `ATUIN_PASSWORD`, then a prompt' -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from register" -s e -l email -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from register" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from logout" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from delete" -s p -l password -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from delete" -s t -l totp-code -d 'The two-factor authentication code for your account, if any' -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from delete" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from change-password" -s c -l current-password -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from change-password" -s n -l new-password -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from change-password" -s t -l totp-code -d 'The two-factor authentication code for your account, if any' -r
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from change-password" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from link" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a login -d 'Login to the configured server'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a register -d 'Register a new account'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a logout -d 'Log out'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a delete -d 'Delete your account, and all synced data'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a change-password -d 'Change your password'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a link -d 'Link your CLI sync account to your Hub account'
complete -c atuin -n "__fish_atuin_using_subcommand account; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a start -d 'Begins a new command in the history'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a end -d 'Finishes a new command in the history (adds time, exit code)'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a tail -d 'Stream history events from the daemon as they are received'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a list -d 'List all items in history'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a last -d 'Get the last command that was run'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a init-store
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a prune -d 'Delete history entries matching the configured exclusion filters'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a dedup -d 'Delete duplicate history entries (that have the same command, cwd and hostname)'
complete -c atuin -n "__fish_atuin_using_subcommand history; and not __fish_seen_subcommand_from start end tail list last init-store prune dedup help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from start" -l author -d 'Author of this command, eg `ellie`, `claude`, or `copilot`' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from start" -l author-kind -d 'Whether a human or an AI agent ran this command' -r -f -a "user\t'A human ran this command'
agent\t'An AI agent ran this command'"
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from start" -l intent -d 'Optional intent/rationale for running this command' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from start" -l command-from-env -d 'Collects the command from the `ATUIN_COMMAND_LINE` environment variable, which does not need escaping and is more compatible between OS and shells'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from start" -l hook -d 'Passed by shell hooks; this flag disables logging to avoid corrupting the terminal and to minimize the amount of time the command takes to run'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from start" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from end" -s e -l exit -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from end" -s d -l duration -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from end" -l hook -d 'Passed by shell hooks; this flag disables logging to avoid corrupting the terminal and to minimize the amount of time the command takes to run'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from end" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from tail" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -s r -l reverse -r -f -a "true\t''
false\t''"
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -l timezone -l tz -d 'Display the command time in another timezone other than the configured default.' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -s f -l format -d 'Available variables: {command}, {directory}, {duration}, {user}, {host}, {author}, {intent}, {exit}, {time}, {session}, and {uuid}' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -l style -d 'Print each entry as JSON, with all of its fields' -r -f -a "json\t'A single JSON array of history entries'
ndjson\t'Newline-delimited JSON: one history entry per line'"
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -s c -l cwd
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -s s -l session
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -l human
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -l cmd-only -d 'Show only the text of the command'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -l print0 -d 'Terminate the output with a null, for better multiline support'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from list" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from last" -l timezone -l tz -d 'Display the command time in another timezone other than the configured default.' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from last" -s f -l format -d 'Available variables: {command}, {directory}, {duration}, {user}, {host}, {author}, {intent}, {time}, {session}, {uuid} and {relativetime}' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from last" -l style -d 'Print each entry as JSON, with all of its fields' -r -f -a "json\t'A single JSON array of history entries'
ndjson\t'Newline-delimited JSON: one history entry per line'"
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from last" -l human
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from last" -l cmd-only -d 'Show only the text of the command'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from last" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from init-store" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from prune" -s n -l dry-run -d 'List matching history lines without performing the actual deletion'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from prune" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from dedup" -s b -l before -d 'Only delete results added before this date, read in the configured timezone unless it carries an explicit offset' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from dedup" -l dupkeep -d 'How many recent duplicates to keep' -r
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from dedup" -s n -l dry-run -d 'List matching history lines without performing the actual deletion'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from dedup" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a start -d 'Begins a new command in the history'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a end -d 'Finishes a new command in the history (adds time, exit code)'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a tail -d 'Stream history events from the daemon as they are received'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a list -d 'List all items in history'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a last -d 'Get the last command that was run'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a init-store
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a prune -d 'Delete history entries matching the configured exclusion filters'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a dedup -d 'Delete duplicate history entries (that have the same command, cwd and hostname)'
complete -c atuin -n "__fish_atuin_using_subcommand history; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l shells -d 'The shells to hook into: zsh, bash, fish and powershell' -r
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l desktop-apps -d 'Which applications desktop capture reads: all of them, or those that `desktop_capture.apps` lists' -r
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l agents -d 'The agents to hook into and connect, of amp, claude-code, codex, copilot, grok, hermes, antigravity, kiro, opencode, pi, omp, vibe' -r
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l sync -d 'Where to sync: `cloud`, `off`, or your own server\'s address' -r
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l sync-mode -d 'How to sync encrypted records: `full`, `upload`, `download`, or `off`' -r
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l upload-threads -d 'Which agent threads Atuin Hub uploads: all, those started in a workspace, or none' -r
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l yes -d 'Set up without asking, as the flags say: sync is off unless `--sync` says otherwise'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l only -d 'Change only what the flags say, without asking, and leave the rest as it is'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-import -d 'Don\'t import the shell history and threads already on this machine'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l shell-history -d 'Capture your shell history [or --no-shell-history]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-shell-history -d 'Don\'t capture your shell history'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l output-capture -d 'Capture what your commands print [or --no-output-capture]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-output-capture -d 'Don\'t capture what your commands print'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l desktop-capture -d 'Capture what your desktop\'s windows show [or --no-desktop-capture]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-desktop-capture -d 'Don\'t capture your desktop'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l threads -d 'Capture your conversations with your agents [or --no-threads]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-threads -d 'Don\'t capture your conversations with your agents'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l agent-history -d 'Capture the commands your agents run [or --no-agent-history]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-agent-history -d 'Don\'t capture the commands your agents run'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l ctrl-r -d 'Search with ctrl-r [or --no-ctrl-r]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-ctrl-r -d 'Leave ctrl-r to your shell'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l up-arrow -d 'Search with the up arrow [or --no-up-arrow]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-up-arrow -d 'Leave the up arrow to your shell'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l ai-resume -d 'Resume agent threads with ctrl-t [or --no-ai-resume]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-ai-resume -d 'Leave ctrl-t to your shell'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l mcp -d 'Let your agents search Atuin over MCP [or --no-mcp]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-mcp -d 'Don\'t let your agents search Atuin over MCP'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l mods -d 'Install Atuin\'s mod in the agents that have Atuin\'s hooks [or --no-mods]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-mods -d 'Take Atuin\'s mod out of your agents'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l daemon -d 'Run the daemon, which thread and output capture need [or --no-daemon]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-daemon -d 'Stop the daemon, and keep it off'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l hub -d 'Turn on Atuin Hub [or --no-hub]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-hub -d 'Turn off Atuin Hub'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l backfill -d 'Upload what this machine has already to Atuin Hub [or --no-backfill]'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -l no-backfill -d 'Upload only what Atuin records from now on'
complete -c atuin -n "__fish_atuin_using_subcommand setup" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand init" -l disable-ctrl-r
complete -c atuin -n "__fish_atuin_using_subcommand init" -l disable-up-arrow
complete -c atuin -n "__fish_atuin_using_subcommand init" -l bind-ai-resume
complete -c atuin -n "__fish_atuin_using_subcommand init" -l disable-ai -d 'No longer does anything: `?` isn\'t bound any more. Kept so old init lines still work'
complete -c atuin -n "__fish_atuin_using_subcommand init" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a auto -d 'Import history for the current shell'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a zsh -d 'Import history from the zsh history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a zsh-hist-db -d 'Import history from the zsh-histdb database'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a bash -d 'Import history from the bash history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a replxx -d 'Import history from the replxx history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a resh -d 'Import history from the resh history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a fish -d 'Import history from the fish history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a nu -d 'Import history from the nu history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a nu-hist-db -d 'Import history from the nu history database'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a xonsh -d 'Import history from xonsh json files'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a xonsh-sqlite -d 'Import history from xonsh sqlite db'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a powershell -d 'Import history from the powershell history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a mcfly -d 'Import history from the McFly database'
complete -c atuin -n "__fish_atuin_using_subcommand import; and not __fish_seen_subcommand_from auto zsh zsh-hist-db bash replxx resh fish nu nu-hist-db xonsh xonsh-sqlite powershell mcfly help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from auto" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from zsh" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from zsh-hist-db" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from bash" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from replxx" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from resh" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from fish" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from nu" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from nu-hist-db" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from xonsh" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from xonsh-sqlite" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from powershell" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from mcfly" -s f -l file -d 'Path to the McFly database. Defaults to the one that McFly uses' -r -F
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from mcfly" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a auto -d 'Import history for the current shell'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a zsh -d 'Import history from the zsh history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a zsh-hist-db -d 'Import history from the zsh-histdb database'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a bash -d 'Import history from the bash history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a replxx -d 'Import history from the replxx history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a resh -d 'Import history from the resh history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a fish -d 'Import history from the fish history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a nu -d 'Import history from the nu history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a nu-hist-db -d 'Import history from the nu history database'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a xonsh -d 'Import history from xonsh json files'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a xonsh-sqlite -d 'Import history from xonsh sqlite db'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a powershell -d 'Import history from the powershell history file'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a mcfly -d 'Import history from the McFly database'
complete -c atuin -n "__fish_atuin_using_subcommand import; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand doctor" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand update" -l version -d 'Update (or roll back) to a specific version, e.g. "18.9.0" or "18.9.0-nightly.1", instead of the channel\'s latest release' -r
complete -c atuin -n "__fish_atuin_using_subcommand update" -l check -d 'Check whether an update is available without installing it'
complete -c atuin -n "__fish_atuin_using_subcommand update" -l prerelease -d 'Update to the latest prerelease, as if `update_channel = "nightly"` were set'
complete -c atuin -n "__fish_atuin_using_subcommand update" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -f -a set -d 'Set a key-value pair'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -f -a delete -d 'Delete one or more key-value pairs'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -f -a get -d 'Retrieve a saved value'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -f -a list -d 'List all keys in a namespace, or in all namespaces'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -f -a rebuild -d 'Rebuild the KV store'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and not __fish_seen_subcommand_from set delete get list rebuild help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from set" -s k -l key -d 'Key to set' -r
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from set" -s n -l namespace -d 'Namespace for the key-value pair' -r
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from set" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from delete" -s n -l namespace -d 'Namespace for the key-value pair' -r
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from delete" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from get" -s n -l namespace -d 'Namespace for the key-value pair' -r
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from get" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from list" -s n -l namespace -d 'Namespace to list keys from' -r
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from list" -s a -l all-namespaces -d 'List all keys in all namespaces'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from list" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from rebuild" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from help" -f -a set -d 'Set a key-value pair'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from help" -f -a delete -d 'Delete one or more key-value pairs'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from help" -f -a get -d 'Retrieve a saved value'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from help" -f -a list -d 'List all keys in a namespace, or in all namespaces'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from help" -f -a rebuild -d 'Rebuild the KV store'
complete -c atuin -n "__fish_atuin_using_subcommand kv; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a status -d 'Print the current status of the record store'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a rebuild -d 'Rebuild a store (eg atuin store rebuild history)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a rekey -d 'Re-encrypt the store with a new key (potential for data loss!)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a compact -d 'Rewrite every record in the compact on-disk encoding and reclaim space'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a purge -d 'Delete all records in the store that cannot be decrypted with the current key'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a verify -d 'Verify that all records in the store can be decrypted with the current key'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a push -d 'Push all records to the remote sync server (one way sync)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a pull -d 'Pull records from the remote sync server (one way sync)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and not __fish_seen_subcommand_from status rebuild rekey compact purge verify push pull help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from status" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from rebuild" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from rekey" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from compact" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from purge" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from verify" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from push" -s t -l tag -d 'The tag to push (eg, \'history\'). Defaults to all tags' -r
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from push" -l host -d 'The host to push, in the form of a UUID host ID. Defaults to the current host' -r
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from push" -l page -d 'Page Size' -r
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from push" -l force -d 'Force push records'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from push" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from pull" -s t -l tag -d 'The tag to push (eg, \'history\'). Defaults to all tags' -r
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from pull" -l page -d 'Page Size' -r
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from pull" -l force -d 'Force pull records'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from pull" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a status -d 'Print the current status of the record store'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a rebuild -d 'Rebuild a store (eg atuin store rebuild history)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a rekey -d 'Re-encrypt the store with a new key (potential for data loss!)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a compact -d 'Rewrite every record in the compact on-disk encoding and reclaim space'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a purge -d 'Delete all records in the store that cannot be decrypted with the current key'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a verify -d 'Verify that all records in the store can be decrypted with the current key'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a push -d 'Push all records to the remote sync server (one way sync)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a pull -d 'Pull records from the remote sync server (one way sync)'
complete -c atuin -n "__fish_atuin_using_subcommand store; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and not __fish_seen_subcommand_from alias var help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and not __fish_seen_subcommand_from alias var help" -f -a alias -d 'List legacy shell aliases synced with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and not __fish_seen_subcommand_from alias var help" -f -a var -d 'List legacy shell and environment variables synced with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and not __fish_seen_subcommand_from alias var help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from alias" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from alias" -f -a list -d 'List all aliases'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from alias" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from var" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from var" -f -a list -d 'List all variables'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from var" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from help" -f -a alias -d 'List legacy shell aliases synced with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from help" -f -a var -d 'List legacy shell and environment variables synced with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand dotfiles; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a new
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a run
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a list
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a get
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a edit
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a delete
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and not __fish_seen_subcommand_from new run list get edit delete help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -s d -l description -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -s t -l tags -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -s s -l shebang -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -l script -r -F
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -l last -d 'Use the last command as the script content' -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -l no-edit -d 'Skip opening editor when using --last'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from new" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from run" -s v -l var -d 'Specify template variables in the format KEY=VALUE' -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from run" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from list" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from get" -s s -l script -d 'Display only the executable script with shebang'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from get" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -s d -l description -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -s t -l tags -d 'Replace all existing tags with these new tags' -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -l rename -d 'Rename the script' -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -s s -l shebang -r
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -l script -r -F
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -l no-tags -d 'Remove all tags from the script'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -l no-edit -d 'Skip opening editor'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from edit" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from delete" -s f -l force
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from delete" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a new
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a run
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a list
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a get
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a edit
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a delete
complete -c atuin -n "__fish_atuin_using_subcommand scripts; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand hook; and not __fish_seen_subcommand_from install help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand hook; and not __fish_seen_subcommand_from install help" -a install
complete -c atuin -n "__fish_atuin_using_subcommand hook; and not __fish_seen_subcommand_from install help" -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand hook; and __fish_seen_subcommand_from install" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand hook; and __fish_seen_subcommand_from help" -f -a install
complete -c atuin -n "__fish_atuin_using_subcommand hook; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and not __fish_seen_subcommand_from init inline session resume help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and not __fish_seen_subcommand_from init inline session resume help" -f -a init -d 'This command is no longer necessary. If you have it in your shell init file, feel free to remove it'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and not __fish_seen_subcommand_from init inline session resume help" -f -a inline -d 'The `?` widget from a shell started before Atuin AI was removed'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and not __fish_seen_subcommand_from init inline session resume help" -f -a session -d '`atuin threads`, as it was called before'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and not __fish_seen_subcommand_from init inline session resume help" -f -a resume -d '`atuin threads resume`, as it was called before'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and not __fish_seen_subcommand_from init inline session resume help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from init" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from inline" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a list -d 'List captured threads, newest first'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a show -d 'Show a thread and its messages. Accepts an id, a harness id or `latest`'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a status -d 'Show whether a thread is captured, and who can open it on Atuin Hub'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a search -d 'Full-text search across captured threads, most relevant first.'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a tail -d 'Follow threads and messages as they are recorded (until interrupted)'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a import -d 'Import every thread the agents have on this machine, including those capture leaves alone: the ones nobody has gone on with since it was turned on'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a push -d 'Capture messages an agent hands over, one JSON object per line on stdin, as capture does its transcript\'s. Messages already captured are skipped'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a resume -d 'Pick a captured thread and resume it'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a enable -d 'What `atuin threads enable` did before `atuin setup` did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from session" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l in -d 'Continue the thread QUERY names (by id, or a unique id prefix) in another agent: it is written out as a new session there, tool calls carried over as its own where it has a like tool (notes where they weren\'t captured whole), and resumed. One that went on separately on several machines needs `--branch`' -r -f -a "claude-code\t''
codex\t''
copilot\t''
grok\t''
hermes\t''
kiro\t''
opencode\t''
pi\t''
omp\t''
vibe\t''
antigravity\t''"
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l branch -d 'The branch of the thread QUERY names to catch up to, to switch to with `--switch`, to fork from with `--fork`, or to continue with `--in`: `this`, `@<host id>`, or the start of its head\'s id. The newest by default; `--in`, and `--switch` with several branches to switch to, need it named' -r
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l filter-mode -d 'The filter the picker opens in (default: global)' -r -f -a "global\t'Every thread, from every host'
host\t'Threads recorded on this host'
workspace\t'Threads whose working directory is inside the current git repository'
directory\t'Threads started in the current directory'
branch\t'Threads on the current git branch of the current repository'"
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l inline-height -d 'Height of the inline picker; 0 for fullscreen' -r
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l keymap-mode -d 'Keymap mode, as passed by the shell widget' -r -f -a "emacs\t''
vim-normal\t''
vim-insert\t''
auto\t''"
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l print -d 'Print the resume command instead of running it'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l fork -d 'Fork the thread QUERY names (by id, or a unique id prefix): it is written out as a new session of the same agent, with the same history, and resumed. The original is left as it is'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l as-is -d 'Resume this machine\'s copy of the thread QUERY names as it is, without catching it up with sync'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l switch -d 'Switch this machine\'s copy of the thread QUERY names to another branch (the one `--branch` names, else the only one it can be switched to), in place, and resume it: the history it shares with that branch is kept as it is, and the branch\'s messages since are appended from sync. The branch it was on stays in atuin, for `--fork` to bring back, and the copy as it was is kept as a backup. Only when sync holds all of it and no agent here has it open'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -l shell-widget -d 'Report the result on stderr for the shell widget'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from resume" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from help" -f -a init -d 'This command is no longer necessary. If you have it in your shell init file, feel free to remove it'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from help" -f -a inline -d 'The `?` widget from a shell started before Atuin AI was removed'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from help" -f -a session -d '`atuin threads`, as it was called before'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from help" -f -a resume -d '`atuin threads resume`, as it was called before'
complete -c atuin -n "__fish_atuin_using_subcommand ai; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a setup -d 'Enable capture for all supported agents, connect local MCP and offer to import conversations'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a list -d 'List captured threads, newest first'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a show -d 'Show a thread and its messages. Accepts an id, a harness id or `latest`'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a status -d 'Show whether a thread is captured, and who can open it on Atuin Hub'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a search -d 'Full-text search across captured threads, most relevant first.'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a tail -d 'Follow threads and messages as they are recorded (until interrupted)'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a import -d 'Import every thread the agents have on this machine, including those capture leaves alone: the ones nobody has gone on with since it was turned on'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a push -d 'Capture messages an agent hands over, one JSON object per line on stdin, as capture does its transcript\'s. Messages already captured are skipped'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a resume -d 'Pick a captured thread and resume it'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a enable -d 'What `atuin threads enable` did before `atuin setup` did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and not __fish_seen_subcommand_from setup list show status search tail import push resume enable help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from setup" -l yes -d 'Import local conversations without prompting. Leave sync and Hub settings alone'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from setup" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -l workspace -d 'Only threads whose working directory is at or under this one' -r -F
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -l since -d 'Only threads active at or after this time, as RFC 3339 (`2026-11-27T18:00:00Z`)' -r
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -l limit -d 'At most this many threads, the most recently active' -r
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -l exclude-subagents -d 'Leave out the threads of subagents'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -l this-host -d 'Only threads captured on this machine, with those from before atuin recorded where each was, which can only be this machine\'s'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from list" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from show" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from show" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from status" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from status" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from search" -l harness -d 'Only search threads from this harness' -r -f -a "claude-code\t''
codex\t''
copilot\t''
grok\t''
hermes\t''
kiro\t''
opencode\t''
pi\t''
omp\t''
amp\t''
vibe\t''
antigravity\t''"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from search" -l limit -d 'Maximum threads to return; 0 for unbounded' -r
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from search" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from search" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from tail" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from tail" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from import" -l harness -d 'Only import threads from this harness' -r -f -a "claude-code\t''
codex\t''
copilot\t''
grok\t''
hermes\t''
kiro\t''
opencode\t''
pi\t''
omp\t''
amp\t''
vibe\t''
antigravity\t''"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from import" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from import" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from push" -l harness -d 'The harness the thread is from' -r -f -a "claude-code\t''
codex\t''
copilot\t''
grok\t''
hermes\t''
kiro\t''
opencode\t''
pi\t''
omp\t''
amp\t''
vibe\t''
antigravity\t''"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from push" -l session -d 'The thread\'s id, as its harness names it' -r
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from push" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l in -d 'Continue the thread QUERY names (by id, or a unique id prefix) in another agent: it is written out as a new session there, tool calls carried over as its own where it has a like tool (notes where they weren\'t captured whole), and resumed. One that went on separately on several machines needs `--branch`' -r -f -a "claude-code\t''
codex\t''
copilot\t''
grok\t''
hermes\t''
kiro\t''
opencode\t''
pi\t''
omp\t''
vibe\t''
antigravity\t''"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l branch -d 'The branch of the thread QUERY names to catch up to, to switch to with `--switch`, to fork from with `--fork`, or to continue with `--in`: `this`, `@<host id>`, or the start of its head\'s id. The newest by default; `--in`, and `--switch` with several branches to switch to, need it named' -r
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l filter-mode -d 'The filter the picker opens in (default: global)' -r -f -a "global\t'Every thread, from every host'
host\t'Threads recorded on this host'
workspace\t'Threads whose working directory is inside the current git repository'
directory\t'Threads started in the current directory'
branch\t'Threads on the current git branch of the current repository'"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l inline-height -d 'Height of the inline picker; 0 for fullscreen' -r
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l keymap-mode -d 'Keymap mode, as passed by the shell widget' -r -f -a "emacs\t''
vim-normal\t''
vim-insert\t''
auto\t''"
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l print -d 'Print the resume command instead of running it'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l fork -d 'Fork the thread QUERY names (by id, or a unique id prefix): it is written out as a new session of the same agent, with the same history, and resumed. The original is left as it is'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l as-is -d 'Resume this machine\'s copy of the thread QUERY names as it is, without catching it up with sync'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l switch -d 'Switch this machine\'s copy of the thread QUERY names to another branch (the one `--branch` names, else the only one it can be switched to), in place, and resume it: the history it shares with that branch is kept as it is, and the branch\'s messages since are appended from sync. The branch it was on stays in atuin, for `--fork` to bring back, and the copy as it was is kept as a backup. Only when sync holds all of it and no agent here has it open'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -l shell-widget -d 'Report the result on stderr for the shell widget'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from resume" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from enable" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a setup -d 'Enable capture for all supported agents, connect local MCP and offer to import conversations'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a list -d 'List captured threads, newest first'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a show -d 'Show a thread and its messages. Accepts an id, a harness id or `latest`'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a status -d 'Show whether a thread is captured, and who can open it on Atuin Hub'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a search -d 'Full-text search across captured threads, most relevant first.'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a tail -d 'Follow threads and messages as they are recorded (until interrupted)'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a import -d 'Import every thread the agents have on this machine, including those capture leaves alone: the ones nobody has gone on with since it was turned on'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a push -d 'Capture messages an agent hands over, one JSON object per line on stdin, as capture does its transcript\'s. Messages already captured are skipped'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a resume -d 'Pick a captured thread and resume it'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a enable -d 'What `atuin threads enable` did before `atuin setup` did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand threads; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and not __fish_seen_subcommand_from unshare share label help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and not __fish_seen_subcommand_from unshare share label help" -f -a unshare -d 'Stop sharing a thread: close it to every organization, revoke its links, and keep it from being shared again'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and not __fish_seen_subcommand_from unshare share label help" -f -a share -d 'Share a thread by link: print a link that opens it on Atuin Hub to whoever has it, making one if it has none'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and not __fish_seen_subcommand_from unshare share label help" -f -a label -d 'Put labels on a thread on Atuin Hub, by name, making each you have none of'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and not __fish_seen_subcommand_from unshare share label help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from unshare" -l style -d 'How output is rendered' -r -f -a "auto\t'Pretty when writing to a terminal, plain otherwise'
plain\t''
pretty\t''
json\t'A single JSON document'
ndjson\t'Newline-delimited JSON: one object per line'"
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from unshare" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from share" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from label" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from help" -f -a unshare -d 'Stop sharing a thread: close it to every organization, revoke its links, and keep it from being shared again'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from help" -f -a share -d 'Share a thread by link: print a link that opens it on Atuin Hub to whoever has it, making one if it has none'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from help" -f -a label -d 'Put labels on a thread on Atuin Hub, by name, making each you have none of'
complete -c atuin -n "__fish_atuin_using_subcommand hub; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l in -d 'Continue the thread QUERY names (by id, or a unique id prefix) in another agent: it is written out as a new session there, tool calls carried over as its own where it has a like tool (notes where they weren\'t captured whole), and resumed. One that went on separately on several machines needs `--branch`' -r -f -a "claude-code\t''
codex\t''
copilot\t''
grok\t''
hermes\t''
kiro\t''
opencode\t''
pi\t''
omp\t''
vibe\t''
antigravity\t''"
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l branch -d 'The branch of the thread QUERY names to catch up to, to switch to with `--switch`, to fork from with `--fork`, or to continue with `--in`: `this`, `@<host id>`, or the start of its head\'s id. The newest by default; `--in`, and `--switch` with several branches to switch to, need it named' -r
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l filter-mode -d 'The filter the picker opens in (default: global)' -r -f -a "global\t'Every thread, from every host'
host\t'Threads recorded on this host'
workspace\t'Threads whose working directory is inside the current git repository'
directory\t'Threads started in the current directory'
branch\t'Threads on the current git branch of the current repository'"
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l inline-height -d 'Height of the inline picker; 0 for fullscreen' -r
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l keymap-mode -d 'Keymap mode, as passed by the shell widget' -r -f -a "emacs\t''
vim-normal\t''
vim-insert\t''
auto\t''"
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l print -d 'Print the resume command instead of running it'
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l fork -d 'Fork the thread QUERY names (by id, or a unique id prefix): it is written out as a new session of the same agent, with the same history, and resumed. The original is left as it is'
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l as-is -d 'Resume this machine\'s copy of the thread QUERY names as it is, without catching it up with sync'
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l switch -d 'Switch this machine\'s copy of the thread QUERY names to another branch (the one `--branch` names, else the only one it can be switched to), in place, and resume it: the history it shares with that branch is kept as it is, and the branch\'s messages since are appended from sync. The branch it was on stays in atuin, for `--fork` to bring back, and the copy as it was is kept as a backup. Only when sync holds all of it and no agent here has it open'
complete -c atuin -n "__fish_atuin_using_subcommand resume" -l shell-widget -d 'Report the result on stderr for the shell widget'
complete -c atuin -n "__fish_atuin_using_subcommand resume" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and not __fish_seen_subcommand_from serve-local install help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and not __fish_seen_subcommand_from serve-local install help" -f -a serve-local
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and not __fish_seen_subcommand_from serve-local install help" -f -a install -d 'Direct scripts using the old install command to setup'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and not __fish_seen_subcommand_from serve-local install help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and __fish_seen_subcommand_from serve-local" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and __fish_seen_subcommand_from install" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and __fish_seen_subcommand_from help" -f -a serve-local
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and __fish_seen_subcommand_from help" -f -a install -d 'Direct scripts using the old install command to setup'
complete -c atuin -n "__fish_atuin_using_subcommand mcp; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and not __fish_seen_subcommand_from status on off help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and not __fish_seen_subcommand_from status on off help" -f -a status -d 'Show Atuin Interrupt status, active sessions, and evaluation counters'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and not __fish_seen_subcommand_from status on off help" -f -a on -d 'Turn background interrupts ON at runtime (globally or for one session)'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and not __fish_seen_subcommand_from status on off help" -f -a off -d 'Instant kill switch: turn background interrupts OFF and clear pending deliveries'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and not __fish_seen_subcommand_from status on off help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from status" -l session -d 'Inspect a single session ID instead of all sessions' -r
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from status" -l json -d 'Output status as JSON'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from status" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from on" -l session -d 'Restrict to a single session ID' -r
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from on" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from off" -l session -d 'Restrict to a single session ID' -r
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from off" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from help" -f -a status -d 'Show Atuin Interrupt status, active sessions, and evaluation counters'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from help" -f -a on -d 'Turn background interrupts ON at runtime (globally or for one session)'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from help" -f -a off -d 'Instant kill switch: turn background interrupts OFF and clear pending deliveries'
complete -c atuin -n "__fish_atuin_using_subcommand interrupt; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped" -l mode -d 'Which version of the film to play' -r -f -a "auto\t'The gfx version in the terminals where it\'s known to play well, and the TUI version elsewhere'
gfx\t'The gfx version in any terminal that can show it, or an error'
tui\t'The TUI version'"
complete -c atuin -n "__fish_atuin_using_subcommand wrapped" -l demo -d 'Play the film on a synthetic user\'s facts (debug builds only)' -r -f -a "typical\t'A balanced developer who works office hours and doesn\'t swear at agents'
agent-heavy\t'An agent wrangler who works late and berates the agents, and whose `bun` habit makes them young'
artisan\t'A hand-typing early riser who thanks the agents that they rarely use'
ancient\t'A veteran with decades-old tools and formal prompts. The terminal age is over 80'
toddler\t'A newcomer with the newest tools who is up around the clock. The terminal age is under 20'
insomniac\t'A developer who is active twenty hours a day and is rude and kind in equal measure'
tie\t'A user and agents with exactly the same number of commands, no threads and no typo'
solo\t'A developer who works alone, with no agent commands and no threads'"
complete -c atuin -n "__fish_atuin_using_subcommand wrapped" -l explain-age -d 'Print how the terminal age came about instead of playing the film (debug builds only)'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped" -l explain-quotes -d 'Print the candidates for the manners quotes instead of playing the film (debug builds only)'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand trick-or-treat" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand default-config" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a get -d 'Get a configuration value from your config.toml file or after defaults and overrides are applied'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a set -d 'Set a configuration value in your config.toml file'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a print -d 'Print all configuration values from your config.toml file in TOML format'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a check -d 'Check your configuration for settings that Atuin does not recognize'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a types -d 'Print the Luau types of atuin.lua and .atuin.lua config files, for your editor'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a enable -d 'Turn on a feature that Atuin is still trying out'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a disable -d 'What `atuin config disable` did before setup did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand config; and not __fish_seen_subcommand_from get set print check types enable disable help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from get" -s r -l resolved -d 'Print the value after defaults and overrides are applied'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from get" -s v -l verbose -d 'Print both the config file value and the resolved value'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from get" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from set" -s t -l type -d 'Store value as an explicit type' -r -f -a "auto\t'Automatically determine the type of the value'
string\t'Store value as a string'
boolean\t'Store value as a boolean'
integer\t'Store value as an integer'
float\t'Store the value as a float'"
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from set" -l force -d 'Set the key even if Atuin does not recognize it'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from set" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from print" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from check" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from types" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from enable" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from disable" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a get -d 'Get a configuration value from your config.toml file or after defaults and overrides are applied'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a set -d 'Set a configuration value in your config.toml file'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a print -d 'Print all configuration values from your config.toml file in TOML format'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a check -d 'Check your configuration for settings that Atuin does not recognize'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a types -d 'Print the Luau types of atuin.lua and .atuin.lua config files, for your editor'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a enable -d 'Turn on a feature that Atuin is still trying out'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a disable -d 'What `atuin config disable` did before setup did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand config; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and not __fish_seen_subcommand_from init org help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and not __fish_seen_subcommand_from init org help" -f -a init -d 'Create a .atuin.lua workspace config file in the current directory'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and not __fish_seen_subcommand_from init org help" -f -a org -d 'Show which organization the threads in a directory are shared with, and the config file that decides it'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and not __fish_seen_subcommand_from init org help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from init" -l org -d 'The organization to share the threads with, by slug. Without it, you\'re asked, and an empty answer shares them with none.' -r
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from init" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from org" -l style -d 'How the answer is printed' -r -f -a "plain\t''
json\t''"
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from org" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from help" -f -a init -d 'Create a .atuin.lua workspace config file in the current directory'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from help" -f -a org -d 'Show which organization the threads in a directory are shared with, and the config file that decides it'
complete -c atuin -n "__fish_atuin_using_subcommand workspace; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand info" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -l daemonize -d 'Internal flag for daemonization'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -l show-logs -d 'Also write daemon logs to the console (useful for debugging)'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -f -a start -d 'Start the daemon server'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -f -a status -d 'Show the daemon\'s current status'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -f -a stop -d 'Stop the daemon gracefully'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -f -a restart -d 'Restart the daemon (stop, then start in background)'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and not __fish_seen_subcommand_from start status stop restart help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from start" -l daemonize
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from start" -l show-logs -d 'Also write daemon logs to the console (useful for debugging)'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from start" -l force -d 'Force start: kill existing daemon process and reset the socket'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from start" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from status" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from stop" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from restart" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from help" -f -a start -d 'Start the daemon server'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from help" -f -a status -d 'Show the daemon\'s current status'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from help" -f -a stop -d 'Stop the daemon gracefully'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from help" -f -a restart -d 'Restart the daemon (stop, then start in background)'
complete -c atuin -n "__fish_atuin_using_subcommand daemon; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand __internal; and not __fish_seen_subcommand_from prepare-search-index pty-proxy-active print-exe persist-clipboard" -f -a prepare-search-index -d 'Tell the daemon to prepare the search index with a filter appropriate for the shell that invoked this command'
complete -c atuin -n "__fish_atuin_using_subcommand __internal; and not __fish_seen_subcommand_from prepare-search-index pty-proxy-active print-exe persist-clipboard" -f -a pty-proxy-active -d 'Check whether the current terminal belongs to a live PTY proxy'
complete -c atuin -n "__fish_atuin_using_subcommand __internal; and not __fish_seen_subcommand_from prepare-search-index pty-proxy-active print-exe persist-clipboard" -f -a print-exe -d 'Print the process ID, a NUL byte, and the path of the current running executable, without a trailing newline'
complete -c atuin -n "__fish_atuin_using_subcommand __internal; and not __fish_seen_subcommand_from prepare-search-index pty-proxy-active print-exe persist-clipboard" -f -a persist-clipboard -d 'Put the text from stdin on the clipboard, and keep it there until another app takes the clipboard'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -l shell -d 'Path to the shell binary that atuin pty-proxy should spawn' -r
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -l debug-markers -d 'Highlight `OSC 18188735` escape sequences used to mark the start and end of command output'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -f -a init -d 'Print shell code to initialize atuin pty-proxy on shell startup'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -f -a rex-reader -d 'Read this terminal\'s output from Rex. `atuin pty-proxy rex-start` runs this'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -f -a rex-start -d 'Start reading this terminal\'s output from Rex, and print the path of the reader\'s socket'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and not __fish_seen_subcommand_from init rex-reader rex-start help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from init" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from rex-reader" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from rex-start" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from help" -f -a init -d 'Print shell code to initialize atuin pty-proxy on shell startup'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from help" -f -a rex-reader -d 'Read this terminal\'s output from Rex. `atuin pty-proxy rex-start` runs this'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from help" -f -a rex-start -d 'Start reading this terminal\'s output from Rex, and print the path of the reader\'s socket'
complete -c atuin -n "__fish_atuin_using_subcommand pty-proxy; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand uuid" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand gen-reference" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and not __fish_seen_subcommand_from play probe help" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and not __fish_seen_subcommand_from play probe help" -f -a play -d 'Plays the film atuin sends on stdin (the contract, design 01)'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and not __fish_seen_subcommand_from play probe help" -f -a probe -d 'Prints what the probe found about this terminal, as JSON'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and not __fish_seen_subcommand_from play probe help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from play" -l protocol -r
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from play" -l any-terminal -d 'Plays in any terminal that can show the film\'s images'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from play" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from probe" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from help" -f -a play -d 'Plays the film atuin sends on stdin (the contract, design 01)'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from help" -f -a probe -d 'Prints what the probe found about this terminal, as JSON'
complete -c atuin -n "__fish_atuin_using_subcommand wrapped-gfx; and __fish_seen_subcommand_from help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand contributors" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand gen-completions" -s s -l shell -d 'Set the shell for generating completions' -r -f -a "bash\t''
elvish\t''
fish\t''
nushell\t''
powershell\t''
zsh\t''"
complete -c atuin -n "__fish_atuin_using_subcommand gen-completions" -s o -l out-dir -d 'Set the output directory' -r
complete -c atuin -n "__fish_atuin_using_subcommand gen-completions" -s h -l help -d 'Print help'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a search -d 'Interactive history search'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a output -d 'Work with captured command output'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a desktop-capture -d 'Control desktop capture and read what it stored'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a stats -d 'Calculate statistics for your history'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a sync -d 'Sync with the configured server'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a login -d 'Login to the configured server'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a logout -d 'Log out'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a register -d 'Register with the configured server'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a key -d 'Print the encryption key for transfer to another machine'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a status -d 'Display the sync status'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a account -d 'Manage your sync account'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a history -d 'Manipulate shell history'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a setup -d 'Setup Atuin features'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a init -d 'Print Atuin\'s shell init script'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a import -d 'Import shell history from file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a doctor -d 'Run the doctor to check for common issues'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a update -d 'Update atuin to the latest version on your release channel'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a kv -d 'Get or set small key-value pairs'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a store -d 'Manage the atuin data store'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a dotfiles -d 'List legacy synced dotfiles data'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a scripts -d 'Manage your scripts with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a hook -d 'Record the commands an AI agent runs, from its hooks'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a ai -d '`atuin threads`, as it was called before, and what old shell init scripts call'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a threads -d 'Search, read and resume your coding agents\' captured threads'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a hub -d 'Manage who can open your threads on Atuin Hub'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a resume -d 'Pick a captured coding-agent thread and resume it (short for `atuin threads resume`)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a mcp -d 'Start an MCP server exposing history search to AI tools (stdio)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a interrupt -d 'Control daemon-native background interrupts across AI coding agents'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a wrapped -d 'Watch a fun, year-in-review film of your commands and agent threads, or pipe it for a text card'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a trick-or-treat -d 'Dig a forgotten command, or a ghost, out of your history'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a default-config -d 'Print the default atuin configuration (config.toml)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a config -d 'Get, set, or print values in your atuin config file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a workspace -d 'Set up the .atuin.lua config file of a project'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a info -d 'Information about Atuin data locations and ENV vars'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a daemon -d 'Manage the background daemon'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a __internal -d 'Internal subcommands, not for direct use by users'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a __internal_ -d 'We want to exclude the `__internal` subcommand from Clap\'s `infer_subcommands`; otherwise, a user could access it simply by typing `atuin _`. However, Clap has no way to disable `infer_subcommands` for a single command. As a workaround, we define a dummy command with the same name but with an extra understore, which forces `__internal` to be typed out in entirety, since any prefix of the name would be ambiguous'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a pty-proxy -d 'PTY proxy for atuin'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a uuid -d 'Generate a UUID'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a gen-reference
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a wrapped-gfx -d '`atuin wrapped-gfx`: the shader side-car. `atuin wrapped` runs atuin itself with [`atuin_wrapped_film::COMMAND`]'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a contributors -d 'List the people who have contributed to Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a gen-completions -d 'Generate shell completions'
complete -c atuin -n "__fish_atuin_using_subcommand help; and not __fish_seen_subcommand_from search output desktop-capture stats sync login logout register key status account history setup init import doctor update kv store dotfiles scripts hook ai threads hub resume mcp interrupt wrapped trick-or-treat default-config config workspace info daemon __internal __internal_ pty-proxy uuid gen-reference wrapped-gfx contributors gen-completions help" -f -a help -d 'Print this message or the help of the given subcommand(s)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from output" -f -a search -d 'Full-text search over captured command output'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a status -d 'Show whether desktop capture is running, and how much it stored'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a stop -d 'Stop desktop capture until `atuin desktop-capture start`'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a start -d 'Resume desktop capture after `atuin desktop-capture stop`'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a log -d 'List the most recent segments, with their ids'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a search -d 'Search the text, applications, and titles of captured windows and notifications'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a delete -d 'Delete the captured windows and notifications of an application, of a time range, with one id, or all of them'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a show -d 'Print the text of a snapshot, of a segment\'s latest snapshot, or of a notification'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a snapshots -d 'List every snapshot of a segment, with the ids that `show` takes'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a stats -d 'Show the store\'s totals, and each application\'s segments of the last 24 hours'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a apps -d 'List the running applications that expose readable content, and add them to the apps setting'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a login -d 'Starts capture at the start of a session. Each login file that setup writes runs this command'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from desktop-capture" -f -a doctor -d 'List the running applications and what each one exposes'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from account" -f -a login -d 'Login to the configured server'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from account" -f -a register -d 'Register a new account'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from account" -f -a logout -d 'Log out'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from account" -f -a delete -d 'Delete your account, and all synced data'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from account" -f -a change-password -d 'Change your password'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from account" -f -a link -d 'Link your CLI sync account to your Hub account'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a start -d 'Begins a new command in the history'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a end -d 'Finishes a new command in the history (adds time, exit code)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a tail -d 'Stream history events from the daemon as they are received'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a list -d 'List all items in history'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a last -d 'Get the last command that was run'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a init-store
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a prune -d 'Delete history entries matching the configured exclusion filters'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from history" -f -a dedup -d 'Delete duplicate history entries (that have the same command, cwd and hostname)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a auto -d 'Import history for the current shell'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a zsh -d 'Import history from the zsh history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a zsh-hist-db -d 'Import history from the zsh-histdb database'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a bash -d 'Import history from the bash history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a replxx -d 'Import history from the replxx history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a resh -d 'Import history from the resh history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a fish -d 'Import history from the fish history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a nu -d 'Import history from the nu history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a nu-hist-db -d 'Import history from the nu history database'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a xonsh -d 'Import history from xonsh json files'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a xonsh-sqlite -d 'Import history from xonsh sqlite db'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a powershell -d 'Import history from the powershell history file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from import" -f -a mcfly -d 'Import history from the McFly database'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from kv" -f -a set -d 'Set a key-value pair'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from kv" -f -a delete -d 'Delete one or more key-value pairs'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from kv" -f -a get -d 'Retrieve a saved value'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from kv" -f -a list -d 'List all keys in a namespace, or in all namespaces'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from kv" -f -a rebuild -d 'Rebuild the KV store'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a status -d 'Print the current status of the record store'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a rebuild -d 'Rebuild a store (eg atuin store rebuild history)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a rekey -d 'Re-encrypt the store with a new key (potential for data loss!)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a compact -d 'Rewrite every record in the compact on-disk encoding and reclaim space'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a purge -d 'Delete all records in the store that cannot be decrypted with the current key'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a verify -d 'Verify that all records in the store can be decrypted with the current key'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a push -d 'Push all records to the remote sync server (one way sync)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from store" -f -a pull -d 'Pull records from the remote sync server (one way sync)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from dotfiles" -f -a alias -d 'List legacy shell aliases synced with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from dotfiles" -f -a var -d 'List legacy shell and environment variables synced with Atuin'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from scripts" -f -a new
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from scripts" -f -a run
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from scripts" -f -a list
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from scripts" -f -a get
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from scripts" -f -a edit
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from scripts" -f -a delete
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from hook" -f -a install
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from ai" -f -a init -d 'This command is no longer necessary. If you have it in your shell init file, feel free to remove it'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from ai" -f -a inline -d 'The `?` widget from a shell started before Atuin AI was removed'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from ai" -f -a session -d '`atuin threads`, as it was called before'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from ai" -f -a resume -d '`atuin threads resume`, as it was called before'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a setup -d 'Enable capture for all supported agents, connect local MCP and offer to import conversations'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a list -d 'List captured threads, newest first'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a show -d 'Show a thread and its messages. Accepts an id, a harness id or `latest`'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a status -d 'Show whether a thread is captured, and who can open it on Atuin Hub'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a search -d 'Full-text search across captured threads, most relevant first.'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a tail -d 'Follow threads and messages as they are recorded (until interrupted)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a import -d 'Import every thread the agents have on this machine, including those capture leaves alone: the ones nobody has gone on with since it was turned on'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a push -d 'Capture messages an agent hands over, one JSON object per line on stdin, as capture does its transcript\'s. Messages already captured are skipped'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a resume -d 'Pick a captured thread and resume it'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from threads" -f -a enable -d 'What `atuin threads enable` did before `atuin setup` did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from hub" -f -a unshare -d 'Stop sharing a thread: close it to every organization, revoke its links, and keep it from being shared again'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from hub" -f -a share -d 'Share a thread by link: print a link that opens it on Atuin Hub to whoever has it, making one if it has none'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from hub" -f -a label -d 'Put labels on a thread on Atuin Hub, by name, making each you have none of'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from mcp" -f -a serve-local
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from mcp" -f -a install -d 'Direct scripts using the old install command to setup'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from interrupt" -f -a status -d 'Show Atuin Interrupt status, active sessions, and evaluation counters'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from interrupt" -f -a on -d 'Turn background interrupts ON at runtime (globally or for one session)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from interrupt" -f -a off -d 'Instant kill switch: turn background interrupts OFF and clear pending deliveries'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a get -d 'Get a configuration value from your config.toml file or after defaults and overrides are applied'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a set -d 'Set a configuration value in your config.toml file'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a print -d 'Print all configuration values from your config.toml file in TOML format'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a check -d 'Check your configuration for settings that Atuin does not recognize'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a types -d 'Print the Luau types of atuin.lua and .atuin.lua config files, for your editor'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a enable -d 'Turn on a feature that Atuin is still trying out'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from config" -f -a disable -d 'What `atuin config disable` did before setup did it, kept so that the scripts still running it say what to run instead'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from workspace" -f -a init -d 'Create a .atuin.lua workspace config file in the current directory'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from workspace" -f -a org -d 'Show which organization the threads in a directory are shared with, and the config file that decides it'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from daemon" -f -a start -d 'Start the daemon server'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from daemon" -f -a status -d 'Show the daemon\'s current status'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from daemon" -f -a stop -d 'Stop the daemon gracefully'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from daemon" -f -a restart -d 'Restart the daemon (stop, then start in background)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from __internal" -f -a prepare-search-index -d 'Tell the daemon to prepare the search index with a filter appropriate for the shell that invoked this command'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from __internal" -f -a pty-proxy-active -d 'Check whether the current terminal belongs to a live PTY proxy'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from __internal" -f -a print-exe -d 'Print the process ID, a NUL byte, and the path of the current running executable, without a trailing newline'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from __internal" -f -a persist-clipboard -d 'Put the text from stdin on the clipboard, and keep it there until another app takes the clipboard'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from pty-proxy" -f -a init -d 'Print shell code to initialize atuin pty-proxy on shell startup'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from pty-proxy" -f -a rex-reader -d 'Read this terminal\'s output from Rex. `atuin pty-proxy rex-start` runs this'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from pty-proxy" -f -a rex-start -d 'Start reading this terminal\'s output from Rex, and print the path of the reader\'s socket'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from wrapped-gfx" -f -a play -d 'Plays the film atuin sends on stdin (the contract, design 01)'
complete -c atuin -n "__fish_atuin_using_subcommand help; and __fish_seen_subcommand_from wrapped-gfx" -f -a probe -d 'Prints what the probe found about this terminal, as JSON'
