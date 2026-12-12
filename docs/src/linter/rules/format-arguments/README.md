# `format-arguments`

Flags a `format` call whose placeholders don't match its arguments.

## Why

`Lang.format("$1$ of $2$", [steps])` crashes with `Array Out Of Bounds Error`,
and the compiler doesn't warn about it. An extra argument is silently ignored,
which usually means a placeholder is missing.

## What it flags

Calls to `Lang.format`, `Toybox.Lang.format` or a bare `format`, where the
format is a string literal and the arguments are an array literal, and:

- A placeholder number is above the array's size.
- An argument has no placeholder.

## What it leaves alone

- Formats or arguments that aren't literals, like a format read from resources.
- Bare `format` calls in a file that declares its own `format` function.

## Example

```monkey-c
Lang.format("$1$ of $2$", [steps]); // flagged, no argument for $2$
Lang.format("$1$", [steps, goal]); // flagged, goal is never used
Lang.format("$1$ of $2$", [steps, goal]); // fine
```

There's no fix, since the rule can't know whether the placeholder or the
argument is the mistake.
