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
- monkey-c-coverage contains the source-instrumentation logic behind
  `rafiki coverage`: splicing probes into function bodies and rewriting jungle
  files. It knows nothing about the CLI, processes or the filesystem beyond
  string rewriting
- monkey-c-jungle contains the parser and printer for jungle files
- monkey-c-bench contains the criterion benchmarks, run with `just bench`. It's
  never published, and reads the SDK samples from an installed SDK since their
  license doesn't allow committing them

## Making changes

- Keep changes minimal and focused on the task. Don't refactor, rename or
  reformat surrounding code that isn't part of the change
- Reuse what exists before adding something new. Look for a similar rule,
  helper or test and follow its structure, naming and file layout
- Prefer the smallest solution that solves the real problem. No new
  abstractions, traits, settings or generic helpers until there's a second
  user for them
- Don't hunt down and fix every edge case just because it's found. Reason about
  whether it's valid Monkey C (see below), how likely it is in real code and
  what the workaround is if it's hit. Avoid code for very rare situations
- When an edge case is deliberately left unhandled, prefer doing nothing (no
  diagnostic, unchanged formatting) over guessing. A false positive or a broken
  format is worse than a missed one
- Don't add dependencies without a clear reason
- If a change touches behaviour users see, update the docs in `docs/` and run
  `just update-docs` when lint rule docs change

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
- Test inputs must be valid Monkey C unless the test is explicitly about error
  recovery. Don't add tests (or code) for syntax `monkeyc` rejects
- Run `just test` and `just clippy` before considering a change done

## Verifying Monkey C with `monkeyc`

Many assumptions about Monkey C syntax and semantics turn out to be wrong, and
there's no complete spec. The compiler is the source of truth. If `monkeyc` is
available (on `PATH`, or under
`~/Library/Application Support/Garmin/ConnectIQ/Sdks/*/bin`), build an example
before adding parser, formatter or lint support for a construct you aren't sure
about, and before claiming something is or isn't valid. Record the outcome in
a comment or test where it explains a decision.

- `monkeyc` only builds projects, not single files. Make a throwaway project
  outside the repo (e.g. in a scratch/tmp dir) with:
  - `monkey.jungle` containing `project.manifest = manifest.xml`
  - `manifest.xml` for a `watch-app` with one product (e.g. `fr965`),
    `entry` naming the `AppBase` subclass, `name="@Strings.AppName"` and
    `launcherIcon="@Drawables.LauncherIcon"`. Both resources are required
  - `resources/strings/strings.xml` and `resources/drawables/` with an icon,
    copied from the SDK's `bin/templates/watch-app/simple`
  - `source/*.mc` with the code under test, inside a class extending
    `Application.AppBase`
- Build with
  `monkeyc -f monkey.jungle -d fr965 -o out.prg -y <key.der> -w -l <level>`.
  `-y` takes any DER private key, a throwaway one works:
  `openssl genrsa -out key.pem 4096 && openssl pkcs8 -topk8 -inform PEM
  -outform DER -in key.pem -out key.der -nocrypt`
- Output is `ERROR:`/`WARNING: <device>: <file>:<line>,<col>: <message>` and
  ends with `BUILD SUCCESSFUL`. Exit code is non-zero on errors
- Errors come in stages. Syntax errors come from the ANTLR grammar
  (`mismatched input ... expecting {...}`), the expected-token list is useful
  for learning what the grammar allows. Only once parsing succeeds do you get
  symbol resolution, type and other semantic errors
- `-l` sets type checking: 0 off, 1 gradual (default), 2 informative, 3 strict.
  Test with `-l 0` to see if something is syntactically and semantically
  valid at all, and with `-l 3` to see if strict typing accepts it
- `-w` adds warnings like unused locals, which helps compare with our lints
- We support every SDK version the SDK Manager offers (8.1.0 to 9.3.1 as of
  writing). Before dropping support for syntax, check that the oldest and the
  newest SDK both reject it. 8.1.0 can't target `fr965`, so use a device like
  `venu2` there
- Something accepted by `monkeyc` may still be rare in practice. Check the SDK
  samples (`<sdk>/samples`) or real projects before treating it as important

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
