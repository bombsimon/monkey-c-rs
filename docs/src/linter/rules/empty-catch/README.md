# `empty-catch`

Flags a `catch` block with nothing in it.

## Why

An empty `catch` swallows the error without a trace. On a watch there's no
debugger, so a silent failure is hard to track down later.

## What it flags

A `catch` block with no statements and no comments. Each `catch` of a `try` is
checked on its own.

## What it leaves alone

A `catch` with a comment explaining why the error is ignored. A
`rafiki: ignore` comment doesn't count as one, so the comment silencing a
finding doesn't make it look unused.

## Example

```monkey-c
// Flagged
try {
    value = Application.Properties.getValue("goal");
} catch (e) {
}

// Fine
try {
    value = Application.Properties.getValue("goal");
} catch (e) {
    // Not set on first launch, the default is used instead
}
```

There's no fix, since only the author knows whether to handle the error or
explain why it's ignored.
