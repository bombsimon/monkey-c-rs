# `negated-comparison`

Flags `!` applied to a parenthesized `==` or `!=`.

## Why

`!(a == b)` makes you read the comparison and then flip it in your head.
`a != b` says the same thing directly.

## What it flags

A `!` in front of a parenthesized `==` or `!=`.

| Comparison  | Written as |
| ----------- | ---------- |
| `!(a == b)` | `a != b`   |
| `!(a != b)` | `a == b`   |

The fix drops the `!` and the parentheses and flips the operator. The
parentheses stay when the comparison sits inside another comparison, arithmetic
or a unary operator, since dropping them would change how it groups, so
`x == !(a == b)` becomes `x == (a != b)`. It's left out, and the finding only
reported, when a comment sits between the `!` and the `(`, since it would be
lost.

## What it leaves alone

- `!(a < b)` and the other orderings, since `a >= b` isn't the same when either
  side is `NaN`.
- `!((a == b))`, with more than one set of parentheses.

## Example

```monkey-c
// Before
if (!(state == STATE_IDLE)) {
    stop();
}

// After
if (state != STATE_IDLE) {
    stop();
}
```
