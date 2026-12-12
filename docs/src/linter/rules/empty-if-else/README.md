# `empty-if-else`

Flags an `if`, `else if` or `else` block with nothing in it.

## Why

An empty branch is usually unfinished code, or something left behind after
removing a line. When it's on purpose, the code reads better without it.

## What it flags

An `if`, `else if` or `else` block with no statements and no comments. A
comment says the block is empty on purpose, but a `rafiki: ignore` comment
doesn't count as one.

## Fix

The fix removes an empty `else`. An empty `if` or `else if` is only reported,
since removing it would also remove its condition, which may have side effects
like a call. The fix is left out when a comment sits between the `if` block and
the `else`, since it would be lost.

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
