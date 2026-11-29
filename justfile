_default:
  @just --list

clippy:
    cargo clippy --workspace --all-features --tests -- -D warnings

doc:
    RUSTDOCFLAGS="-D warnings" cargo doc --workspace --all-features --no-deps --keep-going

docs:
    mdbook build docs
    lychee --offline --include-fragments --index-files index.html --exclude-path docs/book/404.html --no-progress docs/book

# Pass `--check` to report unformatted files instead of fixing them, like CI
format *flags:
    cargo fmt --all {{flags}}

test:
    cargo test --workspace --all-features

update-docs:
    UPDATE_DOCS=1 cargo test -p monkey-c-linter --test rule_docs
