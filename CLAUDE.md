# Project Guidelines

## Architecture

- rafiki is the only binary in the workspace: the `rafiki` CLI, with `fmt`,
  `lint`, `coverage` and `server` subcommands. It also owns all `ariadne`
  diagnostic rendering and the file discovery shared by `fmt` and `lint`.
  Library crates must never gain a `main.rs` or depend on `clap`
- monkey-c-parser contains parser/lexer code to convert Monkey C code to AST
- monkey-c-formatter contains document IR and code to write AST back to code
- monkey-c-linter contains a linter for Monkey C code, based on the parser
- monkey-c-config contains the `rafiki.toml` format, read by both the CLI and
  the LSP so a project resolves settings identically from either. Settings
  layer as defaults -> file -> explicit request, via `*Settings::with_overrides`.
  It depends on monkey-c-formatter for the option types and builds the
  `Formatter` both use, via `FormatSettings::formatter`. It depends on
  monkey-c-linter to know which rules are on by default
- monkey-c-lsp contains the language server, exposed as a library (`serve`) and
  driven by `rafiki server`. It owns stdout, so nothing else may write there
- monkey-c-coverage contains the source-instrumentation logic behind `rafiki
  coverage`: splicing probes into function bodies and rewriting jungle files.
  It knows nothing about the CLI, processes or the filesystem beyond string
  rewriting
- monkey-c-bench contains the criterion benchmarks, run with `just bench`. It's
  never published, and reads the SDK samples from an installed SDK since their
  license doesn't allow committing them

## Styling

- Import statements should always go at the top
- Avoid using import aliases as much as possible
- Avoid importing ambigous types - keep path if it helps clarity (e.g. don't
  import `token::Type` - always refer to `token::Type` with the `token` part
- Use semantic newlines to make code airy and easy to read
  - `return` statements should preceed with a newline
  - Final statement/returning values should be separated by a newline
  - A newline should be added after all block (`{}`)
- Keep happy path to the left and use early returns when possible.
  Prefer `if let .. else {}` pattern where sensible

## Code

- Prefer easy to read/easy to follow code over pre-mature optimizations
- Always run `cargo fmt --all` to format all code
- Always use `cargo clippy --all-features --all-targets` and address all warnings
- Always run `cargo doc` to ensure proper documentation.

## Testing

- Prefer small units of tests over larger integration tests
- For every bug and regression we find, add a snapshot test to ensure we
  document edge cases over time

## Documentation

- Only document WHY some things are made, not WHAT they do. Code should tell
  that
- Avoid commenting on struct fields or enum variants, instead ensure they have
  names and types explaining them
- Describe types and methods at high level to avoid risk of comments getting out
  of date or out of sync with what the code does
- Avoid code separation comments, just group logical units. If it grows to big,
  split over separate files or modules.
- Comments wrap at 100 columns
