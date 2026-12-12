# `switch-fallthrough`

Flags a `case` that runs into the next one without `break`.

## Why

Monkey C falls through to the next `case` unless the arm ends with `break`,
`return`, `throw` or `continue`. It's sometimes on purpose, but a forgotten
`break` runs the next arm's code too.

## What it flags

A `case` with statements that can reach the end of the arm, when another `case`
or `default` follows. An arm counts as leaving when every path through it does,
the same way [`unreachable-code`](../unreachable-code) decides it, so
`if (a) { break; }` on its own isn't enough.

## What it leaves alone

- Empty arms, like `case 1: case 2:`, which share one body.
- The last arm.
- Arms ending with a comment saying it's on purpose. Like `eslint`, any comment
  containing `fallthrough`, `fall through` or `falls through` counts, in any
  case and with or without a hyphen. A `rafiki: ignore[switch-fallthrough]`
  comment doesn't count, since it silences the finding rather than marking the
  fallthrough as on purpose.

## Allowing it for a whole `switch`

When a `switch` falls through on purpose in many arms, a
[`rafiki: ignore`](../../../linter#suppressing-findings) comment on its own line
above it covers every arm, instead of one comment per arm:

```monkey-c
// rafiki: ignore[switch-fallthrough] each level adds the items of the ones below
switch (level) {
    case LEVEL_ALL:
        addItem(:battery);
    case LEVEL_SOME:
        addItem(:steps);
    case LEVEL_FEW:
        addItem(:time);
}
```

It also silences any fallthrough added to that `switch` later, so prefer a
`// fallthrough` comment on the arms that need it when there are only a few.

## Example

```monkey-c
switch (key) {
    case KEY_ENTER:
        stopCalibration(); // flagged, also runs startTimer()
    case KEY_START:
        startTimer();
        break;
    case KEY_ALL:
        addItem(:battery);
        // fallthrough
    case KEY_SOME:
        addItem(:steps);
        break;
}
```

There's no fix, since the rule can't know whether the `break` is missing or the
fallthrough is on purpose.
