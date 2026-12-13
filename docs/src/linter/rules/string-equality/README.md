# `string-equality`

Flags an `==` or `!=` where one side is a string literal.

## Why

`==` compares Strings by reference, so it's false even when both sides hold the
same text, even for `"abc" == "abc"` written inline, and `!=` is always true.
The code reads as if it compares values and never does, like
`value.toLower() == "true"`, so the branch silently never runs. `equals()`
compares the text. `switch` and dictionary keys already compare by value, which
makes `==` the odd one out.

## What it flags

An `==` or `!=` where either side is a string literal. A literal is always a
String, so this is certain without any type information.

| Comparison | Written as       |
| ---------- | ---------------- |
| `a == "x"` | `"x".equals(a)`  |
| `"x" == a` | `"x".equals(a)`  |
| `a != "x"` | `!"x".equals(a)` |

The literal goes first because `"x".equals(null)` is `false`, while
`a.equals("x")` crashes when `a` is `null`.

## Fix safety

The fix is [unsafe](../../../linter#unsafe-fixes), as it changes what the
program does, from always false, or always true for `!=`, to comparing the
text. That's the only behaviour the code could have meant, but a branch that
never ran before will start running, or one that always ran will start being
skipped.

## What it leaves alone

- Comparisons between two non-literals, like `a == b`, since their types aren't
  known.
- `== null` and `!= null`.
- `case "abc":` in a `switch`, which compares by value.

## Example

With `rafiki lint --fix --unsafe-fixes`:

```monkey-c
// Before
if (mode == "stop") {
    stop();
}

return value.toLower() != "true";

// After
if ("stop".equals(mode)) {
    stop();
}

return !"true".equals(value.toLower());
```
