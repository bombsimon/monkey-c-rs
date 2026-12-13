# `lang-format-arguments`

Flags a `Lang.format` call whose placeholders don't match its arguments.

## Why

`Lang.format("$1$ of $2$", [steps])` crashes with `Array Out Of Bounds Error`,
and the compiler doesn't warn about it. An extra argument is silently ignored,
which usually means a placeholder is missing.

## What it flags

Calls to `Lang.format` or `Toybox.Lang.format`, where the format is a string
literal and the arguments are an array literal, and:

- A placeholder number is above the array's size.
- An argument has no placeholder.

## What it leaves alone

- Formats or arguments that aren't literals, like a format read from resources.
- A bare `format(...)`. Neither `import` nor `using` brings `format` into scope
  on its own, so it's always some other function, possibly declared in another
  file.
- A call through an alias, like `L.format(...)` after `using Toybox.Lang as L`.

## Example

```monkey-c
Lang.format("$1$ of $2$", [steps]); // flagged, no argument for $2$
Lang.format("$1$", [steps, goal]); // flagged, goal is never used
Lang.format("$1$ of $2$", [steps, goal]); // fine
```

There's no fix, since the rule can't know whether the placeholder or the
argument is the mistake.
