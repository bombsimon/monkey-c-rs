# Editor integration

`rafiki server` is a [language server][lsp], so any editor that supports the
protocol can use the formatter and linter while you work. It gives you:

- Lint findings and syntax errors as you type.
- Formatting of the whole file, for example on save.
- Lint fixes as code actions, either for a single finding or for the whole file.
  [Unsafe fixes](../linter#unsafe-fixes) are only offered for a single finding,
  so fixing the whole file on save never changes what the code does.
- A code action to [ignore a finding](../linter#suppressing-findings) with a
  `rafiki: ignore` comment.

The server is meant to run next to the language server that comes with the
Connect IQ SDK, which handles code navigation like going to a definition. It
doesn't try to replace it.

## Setting it up

For VS Code, install the [extension](vscode), which also installs and updates
`rafiki` for you. Setup for Neovim is covered in [Neovim](neovim), and
[garmin-monkeyc.nvim] shows how to run both servers together.

In any other editor, point it at the command `rafiki server` for `.mc` files.
The server talks over stdio and needs nothing else, so any editor that can start
a custom language server works.

## Settings

The server reads the same `rafiki.toml` as the command line, found from the root
of the workspace your editor opens, so formatting from the editor gives the same
result as `rafiki fmt`. To use a specific file, or none at all, start it with
`rafiki server --config path/to/rafiki.toml` or `rafiki server --no-config`.
Settings can't be sent by the editor.

Settings are read when the server starts, so restart it after changing them.

## Good to know

- A file that doesn't parse can't be formatted, so formatting does nothing
  until the syntax error is fixed. The error shows up as a diagnostic.
- Each lint finding is a warning tagged with its rule name, like
  `bool-comparison`.
- Code a finding says does nothing, like unreachable code, an unused variable
  or an unused `private` function, is marked as unnecessary so editors that
  support it draw it faded. For a function the warning stays on its name and a
  separate hint fades the whole function.
- Fixing the whole file keeps fixing until nothing is left to fix, like
  `rafiki lint --fix`, so fixes that overlap or that only show up after another
  fix are applied too.

[garmin-monkeyc.nvim]: https://github.com/bombsimon/garmin-monkeyc.nvim
[lsp]: https://microsoft.github.io/language-server-protocol/
