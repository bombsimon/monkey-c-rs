# `unused-variable`

Flags a local variable that's never read.

## Why

An unused local is leftover code, or a sign something was forgotten, like a
value computed but never drawn. The compiler only reports it with `-w` at build
time, so you don't see it while editing.

## What it flags

A `var` inside a function that's never read. Assigning to it, with `=`, a
compound assignment like `+=` or a `count++;` statement, doesn't count as a
read. Neither does arithmetic on itself, like `count = count + 1`, which is the
same as `count += 1`: the old value never goes anywhere else. A `++` inside an
expression, like `g(count++)`, and passing it on, like `count = next(count)`,
do count.

Names are matched across the whole function, so a local is only reported when
no other local of the same name is read either.

## What it leaves alone

- Parameters, since SDK callbacks like `onUpdate(dc)` have fixed signatures.
- Members and module variables.
- `catch (e)` bindings.
- Names starting with `_`, like `rustc` and `ruff` do, to mark a value that's
  unused on purpose.

## Example

```monkey-c
function onUpdate(dc as Dc) as Void {
    var width = dc.getWidth();
    var label = "Steps"; // flagged

    dc.drawText(width / 2, 10, Graphics.FONT_SMALL, "Hi", Graphics.TEXT_JUSTIFY_CENTER);
}
```

There's no fix, like in `rustc` and `ruff`. Deleting code is too invasive, and
an unused local often means something was forgotten rather than left over.
