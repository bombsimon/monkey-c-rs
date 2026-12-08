# `bool-comparison`

Flags a comparison with `true` or `false`, which can be written as the value
itself or its negation.

## Why

`if (ready == true)` says the same thing as `if (ready)`, and
`if (ready == false)` the same as `if (!ready)`. The comparison only adds
something to read past.

## What it flags

An `==` or `!=` where one side is `true` or `false`, on either side:

| Comparison   | Written as |
| ------------ | ---------- |
| `x == true`  | `x`        |
| `x != false` | `x`        |
| `x == false` | `!x`       |
| `x != true`  | `!x`       |

When the fix negates a comparison or a ternary, it adds parentheses so the `!`
applies to all of it: `a < b == false` becomes `!(a < b)`.

## Fix safety

The fix is [unsafe](../../../linter#unsafe-fixes), as the linter can't tell whether the
value is a `Boolean`. When `ready` is `null`, `ready == false` is false but
`!ready` is true, so an unset value takes the other branch. Values that may be
`null` are common, like a setting read with `Properties.getValue`.

## What it leaves alone

- A comparison between two literals, like `true == false`.
- Other operators, like `count > 0`.

## Example

With `rafiki lint --fix --unsafe-fixes`:

```monkey-c
// Before
if (ready == true) {
    start();
}

return done != false;

// After
if (ready) {
    start();
}

return done;
```
