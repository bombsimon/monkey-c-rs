# `duplicate-case`

Flags a `case` label written the same as an earlier one in the same `switch`.

## Why

Only the first matching `case` runs, so a repeated label can never match. It's
usually a copy and paste mistake where another value was meant.

## What it flags

Two labels in the same `switch` that are written the same, ignoring whitespace,
like `case 5:` twice or `case instanceof Number:` twice. They don't have to be
next to each other.

## What it leaves alone

- Different spellings of the same value, like `case 1:` and `case ONE:`, or
  `case KEY_UP:` and `case Ui.KEY_UP:`, since constants aren't resolved.
- Labels with a function call, `new`, an assignment or `++` / `--`, since
  those can give a different result each time.
- The same label in two different `switch` statements, including one nested in
  the other.

## Example

```monkey-c
switch (key) {
    case KEY_UP:
        previous();
        break;
    case KEY_DOWN:
        next();
        break;
    case KEY_UP: // never matches, meant KEY_ENTER?
        select();
        break;
}
```

There's no fix, since the rule can't know which label was meant.
