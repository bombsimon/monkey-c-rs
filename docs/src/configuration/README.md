# Configuration

Settings live in a `rafiki.toml` at the root of your project. Every setting is
optional, and a project without the file uses the defaults. The available
settings are listed under [Settings](settings).

```toml
[format]
line-width = 111
alignment = true

[lint]
disable = ["too-many-arguments"]

[files]
exclude = ["bin/**", "vendor/**"]
```

## Where it's read from

`rafiki` uses the nearest `rafiki.toml` in or above the first path you pass it,
so it finds the project's settings from anywhere inside the project. The
language server looks from the root of the workspace your editor opens.

The search goes all the way up, so a `rafiki.toml` in your home directory acts
as your own defaults for every project without one. The nearest file is used
on its own, so a project's file replaces it rather than adding to it.

To use a specific file, or none at all:

```sh
rafiki fmt --config path/to/rafiki.toml
rafiki fmt --no-config
```

## What takes precedence

A setting can come from three places, and each one overrides the one before it:

1. The default.
2. `rafiki.toml`.
3. A flag on the command line.

Only the settings you actually pass override anything, so `--line-width 80`
changes the width and keeps the rest of the file. A list given as a flag
replaces the list from the file instead of adding to it, so
`--disable too-many-arguments` disables exactly that one rule.

## Mistakes in the file

An unknown key is an error, so a typo doesn't silently do nothing:

```text
rafiki: rafiki.toml: TOML parse error at line 2, column 1
  |
2 | line_width = 40
  | ^^^^^^^^^^
unknown field `line_width`, expected one of `line-width`, `alignment`, `short-array-element-width`, `union-style`, `nullable`, `annotation-separator`, `resource-ref`, `modifier-order`, `parens`, `sort-imports`, `exclude`, `numbers`
```

On the command line that stops the run with exit code `2`. The language server
shows the error in your editor instead and carries on with the defaults, so you
keep your diagnostics while you fix the file.

An invalid glob in an `exclude` or `per-file-ignores` setting is reported the
same way, except that the language server only drops that one glob and keeps
the rest of the file, so a typo doesn't start formatting the files your other
excludes protect.
