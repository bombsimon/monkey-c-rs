# `unused-using`

Flags a `using` whose module is never referenced in the file.

## Why

Leftover `using` lines make it look like the file depends on modules it
doesn't, and they pile up as code moves around.

## What it flags

A `using` whose module name, or its `as` alias, never appears anywhere else in
the file. Any identifier with that name counts, in code or in a type annotation,
whatever it refers to. Comments and strings don't count.

## Fix

The fix removes the `using` line. It's
[unsafe](../../../linter#unsafe-fixes): a `using` only resolves names in its own
file when compiling, but inside a class the compiler accepts a module name like
`Math` with no `using` at all, and leaves it to the runtime. The fix is left out
when something else shares the line.

## What it leaves alone

`import`, which also brings every class of the module into scope, like `Dc`
from `Toybox.Graphics`. Knowing whether it's used needs the module's class
list.

## Example

```monkey-c
// Before
using Toybox.Graphics as Gfx;
using Toybox.Math;
using Toybox.System;

function draw(dc) {
    dc.setColor(Gfx.COLOR_WHITE, Gfx.COLOR_BLACK);
}

// After
using Toybox.Graphics as Gfx;

function draw(dc) {
    dc.setColor(Gfx.COLOR_WHITE, Gfx.COLOR_BLACK);
}
```
