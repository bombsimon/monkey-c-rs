# `if-same-then-else`

Flags an `if` / `else` or a ternary where both branches do the same thing.

## Why

When both branches are the same, the condition doesn't matter. That can be a
copy and paste mistake where one branch was meant to differ, or branches kept
alike on purpose, like a lookup table where some entries share a value. Either
way it's worth a look, and the deliberate ones can usually be merged.
[`ifs-same-cond`](../ifs-same-cond) catches the same mistake in conditions.

## What it flags

- An `if` and its `else` with the same statements.
- Two branches next to each other in an `else if` chain with the same
  statements.
- A ternary like `c ? a : a`.

Comments and formatting are ignored when comparing.

## What it leaves alone

- `switch` arms with the same body, which are often grouped on purpose.
- Empty branches, which are usually placeholders.
- Branches with the same body that aren't next to each other, since the branch
  in between still decides what runs.

## Example

```monkey-c
var color = isAlert ? Graphics.COLOR_WHITE : Graphics.COLOR_WHITE;

if (dc.getHeight() == 148) {
    drawBluetooth(dc, 140, 4);
} else {
    drawBluetooth(dc, 140, 4);
}
```

There's no fix, since the rule can't know what the branch should have been.
