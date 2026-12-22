# Linter

The linter finds code that is likely a mistake or harder to read than it needs
to be. Each finding names the rule behind it, and every rule has a page under
[Rules](rules) explaining what it looks for and why.

How code is spelled when every spelling means the same, like `or` or `|` in a
union type, is up to the [formatter](../formatter#rewrites) instead.

```sh
rafiki lint
```

```text
[bool-comparison] Warning: `isPm == true` can be written as `isPm`
   ╭─[ source/Clock.mc:4:21 ]
   │
 4 │     var afternoon = isPm == true;
   │                     ──────┬─────
   │                           ╰─────── `isPm == true` can be written as `isPm`
   │
   │ Note: unsafe fix: replace with `isPm`
   │       apply it with `--fix --unsafe-fixes`
───╯
```

## Fixing findings

Many rules come with a fix, which `--fix` applies:

```sh
rafiki lint --fix
rafiki fmt
```

`--fix` lints and fixes again until nothing more can be fixed, so it also
applies fixes that overlapped another one or that only show up after another
fix, like merging two `if`s and then simplifying the result. It stops after 10
passes, which would mean two fixes keep undoing each other, and asks you to
report it.

A fix only changes the code the finding is about and leaves the rest as it is,
so run the formatter afterwards to tidy up the layout. Findings without a fix
are still reported, and the command exits with `1` while any remain.

### Unsafe fixes

Some fixes change what the code does, even when the new behaviour is almost
certainly what was meant. These are unsafe and `--fix` leaves them alone. The
finding says there's an unsafe fix and how to apply it:

```sh
rafiki lint --fix --unsafe-fixes
```

Set [`unsafe-fixes`](../configuration/settings#unsafe-fixes) to `true` in
`rafiki.toml` to always apply them. The [rules table](rules) marks the rules
that have unsafe fixes, and the editor offers them one finding at a time but
never when fixing the whole file.

## Choosing rules

Most rules run by default. To turn more of them on, use
[`extend-enable`](../configuration/settings#extend-enable). To turn rules off,
or to run only a few, use [`enable` and `disable`](../configuration/settings#lint)
in `rafiki.toml` or the matching flags. `enable = ["all"]` runs every rule.

```sh
rafiki lint --extend-enable naming-convention
rafiki lint --disable too-many-arguments
rafiki lint --list-rules
```

### Groups

Every rule belongs to one group, and a group's name works anywhere a rule's does
in the settings and flags:

| Group         | What its rules find                                    | Default |
| ------------- | ------------------------------------------------------ | ------- |
| `correctness` | Code that's almost certainly wrong                     | On      |
| `suspicious`  | Code that's likely a mistake, or left behind by one    | On      |
| `style`       | Code with a more common way to write it                | On      |
| `complexity`  | Code that's more complicated than it has to be         | On      |
| `pedantic`    | Opinionated or noisy rules, not for every project      | Off     |
| `beta`        | Rules still being worked on, which may be wrong        | Off     |

To get the opinionated rules too, except for one you disagree with:

```toml
[lint]
extend-enable = ["pedantic"]
disable = ["one-class-per-file"]
```

Or to only look for real bugs:

```sh
rafiki lint --enable correctness,suspicious
```

The most specific name wins, so a rule beats its group and a group beats `all`,
whichever list they're in. When the same name is both enabled and disabled, it's
disabled. The [rules table](rules) and `rafiki lint --list-rules` show which
group each rule is in. A rule added in a later version follows its group.
A `beta` rule moves to another group once it's finished.

## Suppressing findings

To keep a rule on but silence it in one place, add a `rafiki: ignore` comment
with the rules to skip. Anything after `]` is an optional reason.

```monkey-c
// rafiki: ignore[naming-convention] name comes from the SDK callback
function onUpdate_legacy(dc as Dc) as Void {
    var ok = a == true; // rafiki: ignore[bool-comparison]
}
```

A comment on its own line covers the whole declaration or statement below it
and everything inside it, like the function above, including its annotations.
Above a `switch` or `if`, it covers every arm or branch. A comment at the end of
a line covers that line and the statement it ends, so it still applies after
the formatter splits a long statement over several lines.

To silence a rule for a whole file, use `rafiki: file-ignore` before any code:

```monkey-c
// rafiki: file-ignore[one-class-per-file] the view and its delegate belong together
```

Every comment has to name its rules; there's no way to silence all of them at
once.

To silence rules for whole paths, like every test file, use
[`per-file-ignores`](../configuration/settings#per-file-ignores) in
`rafiki.toml` instead. To skip linting some paths entirely, use
[`exclude`](../configuration/settings#exclude-1).

Suppressions are checked too. [`unused-ignore`](rules/unused-ignore) flags a
rule with nothing left to silence, and `--fix` removes it.
[`invalid-directive`](rules/invalid-directive) flags a `rafiki:` comment that
can't be read, like one naming a rule that doesn't exist.
