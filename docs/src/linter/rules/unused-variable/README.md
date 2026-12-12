# `unused-variable`

Flags a local variable that's never read.

## Why

An unused local is leftover code, or a sign something was forgotten, like a
value computed but never drawn. The compiler only reports it with `-w` at build
time, so you don't see it while editing.

## What it flags

A `var` inside a function that's never read. Assigning to it, with `=`, a
compound assignment like `+=` or a `count++;` statement, doesn't count as a
read. A `++` inside an expression, like `g(count++)`, does.

Names are matched across the whole function, so a local is only reported when
no other local of the same name is read either.

## Fix

The fix removes the declaration when its value is a literal or another
variable, so nothing it does is lost. It's left out when the value has a call,
an index or any other operation, when the variable is assigned to later, when
the `var` declares more than one name, or when something else shares its line.

## What it leaves alone

- Parameters, since SDK callbacks like `onUpdate(dc)` have fixed signatures.
- Members and module variables.
- `catch (e)` bindings.
- Names starting with `_`, like `rustc` and `ruff` do, to mark a value that's
  unused on purpose.

## Example

```monkey-c
// Before
function onUpdate(dc as Dc) as Void {
    var width = dc.getWidth();
    var label = "Steps";

    dc.drawText(width / 2, 10, Graphics.FONT_SMALL, "Hi", Graphics.TEXT_JUSTIFY_CENTER);
}

// After
function onUpdate(dc as Dc) as Void {
    var width = dc.getWidth();

    dc.drawText(width / 2, 10, Graphics.FONT_SMALL, "Hi", Graphics.TEXT_JUSTIFY_CENTER);
}
```
