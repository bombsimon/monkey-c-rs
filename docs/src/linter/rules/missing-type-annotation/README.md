# `missing-type-annotation`

Flags a function parameter, return type or member variable without a type.

This rule is in the [`beta`](../../../linter#groups) group, which is off by
default, since a future SDK can add methods to `Lang.Object` that the rule
doesn't know about and would flag. Turn it on with
[`extend-enable`](../../../configuration/settings#extend-enable).

## Why

Untyped code gets no help from the type checker, and strict type checking
(`-l 3`) rejects it. The rule flags what strict mode reports, so a project can
find and fix it before turning strict mode on.

## What it flags

- Function parameters without `as`.
- Functions without a return type, except `initialize`, where the compiler
  rejects one.
- Variables declared with `var` in a class, a module or at the top of a file,
  without a type.

## What it leaves alone

- Functions in a class that `extends` another, other than `initialize`. Strict
  mode takes the types of an override like `onUpdate(dc)` from the parent, and
  the rule can't tell an override from a new function, since the parent may be
  in another file or the SDK.
- Methods of `Lang.Object`, such as `equals` and `toString`, in any class,
  since every class extends it.
- A function, class or member under `(:typecheck(false))`, which strict mode
  skips too.
- Local variables, which can't be typed.
- Constants, whose type comes from their value.

## Example

```monkey-c
class StepView extends WatchUi.View {
    var steps; // flagged
    var goal as Number = 10000; // fine

    function onUpdate(dc) { // fine, it may override the parent's method
        View.onUpdate(dc);
    }
}

class Gauge {
    function progress(current) { // flagged twice
        return current * 100;
    }
}
```

There's no fix, since the rule can't know the type that was meant.
