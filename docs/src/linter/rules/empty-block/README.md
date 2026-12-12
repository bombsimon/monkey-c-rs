# `empty-block`

Flags an `if`, `else if` or `else` block with nothing in it.

## Why

An empty branch is usually unfinished code, or something left behind after
removing a line. When it's on purpose, the code reads better without it.

## What it flags

An `if`, `else if` or `else` block with no statements and no comments.

## Fix

The fix removes an empty `else`. An empty `if` or `else if` is only reported,
since removing it would also remove its condition, which may have side effects
like a call. The fix is left out when a comment sits between the `if` block and
the `else`, since it would be lost.

## What it leaves alone

- A block with a comment, which says it's empty on purpose. A
  `rafiki: ignore` comment doesn't count as one.
- Empty functions, since overriding an SDK callback like `onHide()` with
  nothing is common.
- Empty loops, like `while (poll()) {}`.
- `catch`, which [`empty-catch`](../empty-catch) covers.

## Example

```monkey-c
// Before
if (isActive) {
    drawTimer(dc);
} else {
}

// After
if (isActive) {
    drawTimer(dc);
}
```
