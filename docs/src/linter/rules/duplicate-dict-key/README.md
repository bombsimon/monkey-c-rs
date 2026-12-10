# `duplicate-dict-key`

Flags a key written the same as an earlier one in the same dictionary literal.

## Why

The last value silently wins, so the earlier one is dead code. Usually one of
them was meant to be a different key, or one was left behind after an edit.

## What it flags

Two keys in the same dictionary that are written the same, ignoring whitespace,
like `:font` twice, `-1` twice or `Ui.KEY_UP` twice. They don't have to be next
to each other.

## What it leaves alone

- Different spellings of the same value, like `1` and `0x1`, or `KEY_UP` and
  `Ui.KEY_UP`, since constants aren't resolved.
- Keys with a function call, `new`, an assignment or `++` / `--`, since those
  can give a different value each time.
- Array and dictionary literals as keys, since each one is a new object and so
  a different key.
- The same key in two different dictionaries, including one nested in the
  other.

## Example

```monkey-c
var options = {
    :labelFont => Graphics.FONT_SMALL,
    :labelFont => Graphics.FONT_XTINY, // overwrites the line above
    :color => Graphics.COLOR_WHITE,
};
```

There's no fix, since the rule can't know which key was meant.
