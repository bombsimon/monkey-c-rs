# `complex-function`

Flags a function with a
[cyclomatic complexity](https://en.wikipedia.org/wiki/Cyclomatic_complexity)
over 10, or the limit you set.

This rule is in the [`pedantic`](../../../linter#groups) group, which is off by
default, since it's a hint to split a function up rather than a bug. Turn it on
with
[`extend-enable`](../../../configuration/settings#extend-enable).

## Why

Functions with many branches are hard to read and test.

## What it flags

Functions whose cyclomatic complexity is over 10, the limit McCabe proposed
with the metric and `ruff`'s default. It starts at 1 and each `if`, `else if`,
`case`, loop, `catch`, `?:`, `&&` and `||` adds one, the same as `eslint`'s
`complexity`. `else` and `default` don't, since they're the path taken when
nothing else is. Change the limit with
[`max-complexity`](../../../configuration/settings#complex-function-max-complexity):

```toml
[lint.complex-function]
max-complexity = 15
```

## Example

```monkey-c
// Flagged, complexity 11
function onUpdate(dc as Dc) as Void {
    if (a) {}
    if (b && c) {}
    for (var i = 0; i < n; i++) {
        if (d || e) {}
    }
    switch (f) {
        case 1:
        case 2:
        case 3:
            break;
    }
    var g = h ? 1 : 2;
}
```

There's no fix, since how to split the function is up to the author.
