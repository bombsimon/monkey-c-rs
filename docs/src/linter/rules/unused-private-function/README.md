# `unused-private-function`

Flags a `private` function that's never used in its class.

## Why

A `private` function can only be called from its own class, so if nothing there
uses it, it's dead code. It still takes up space in the app, which is tight on
most watches.

## What it flags

A `private` function whose name never appears anywhere else in its class,
neither as a call like `f()` or `me.f()` nor as a symbol like `method(:f)`. A
function that only calls itself counts as unused.

This includes a `private` override of a parent's method, like an SDK callback
such as `onUpdate` or a method the parent class calls itself. The compiler
accepts it, but neither the runtime nor the parent ever reaches it, so they keep
calling the parent's version. Drop `private` to make the override run.

The linter only sees one file, so it can't tell whether a function in a class
that extends another is such an override. The message for those says to remove
`private` if it is.

## What it leaves alone

- `hidden`, `protected` and public functions, since subclasses in other files
  can call them.
- `private function initialize()`, which `new` calls.
- Functions in modules or outside a class.

Any use of the name counts, even one that could be something else, like
`other.f()` or a local called `f`. That keeps the rule from flagging a
function that might be used.

## Example

```monkey-c
// Before
class SalahCalculator {
    function getTimeZone() {
        return System.getClockTime().timeZoneOffset;
    }

    private function getTimeZoneOld() {
        return 0;
    }
}

// After
class SalahCalculator {
    function getTimeZone() {
        return System.getClockTime().timeZoneOffset;
    }
}
```

There's no fix, since whether to delete the function or start calling it is up
to the author.
