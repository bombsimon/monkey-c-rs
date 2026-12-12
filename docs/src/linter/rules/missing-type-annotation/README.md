# `missing-type-annotation`

Flags a function parameter, return type or member variable without a type.

This rule is off by default, since plenty of projects aren't typed. Turn it on
with [`extend-enable`](../../../configuration/settings#extend-enable).

## Why

Untyped code gets no help from the type checker, and it makes moving a project
to strict type checking (`-l 3`) harder. Strict mode only reports untyped
parameters and members, not missing return types.

## What it flags

- Function parameters without `as`.
- Functions without a return type, except `initialize`, where the compiler
  rejects one. An override of an SDK method like `onUpdate(dc)` counts too,
  since the rule can't see the SDK's signature.
- Variables declared with `var` in a class, a module or at the top of a file,
  without a type.

## What it leaves alone

- Local variables, which can't be typed.
- Constants, whose type comes from their value.

## Example

```monkey-c
class StepView extends WatchUi.View {
    var steps; // flagged
    var goal as Number = 10000; // fine

    function initialize() { // fine, constructors can't have a return type
        View.initialize();
    }

    function progress(current) { // flagged twice
        return current * 100 / goal;
    }
}
```

There's no fix, since the rule can't know the type that was meant.
