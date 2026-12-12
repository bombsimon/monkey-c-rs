# `unreachable-code`

Flags statements that can never run.

## Why

Code after a `return` never runs. It's often an early `return` left in while
debugging, or a `break` in the wrong place. The compiler only reports it with
`-w` and type checking on, at build time.

## What it flags

Statements in the same block that come after:

- A `return`, `throw`, `break` or `continue`.
- An `if` with an `else` where every branch ends that way.
- A `while (true)`, `do { } while (true)` or `for (;;)` loop with no `break`
  out of it. A `break` in a nested loop or `switch` doesn't count, since it
  only leaves that one.
- A `switch` with a `default`, where the last arm ends that way and no `break`
  leaves the `switch`. Earlier arms fall through to the last one, so they don't
  need to.
- A `try` where the body and every `catch` end that way, or the `finally`
  does.

Everything after the first such statement is reported as one finding.

## What it leaves alone

- Conditions that need evaluating, like `if (false)` or `while (1 > 0)`. Only
  a literal `true` makes a loop endless.
- An `if` without an `else`, since it finishes when no condition holds.
- A `do { return; } while (x)`, since only a literal `true` condition counts.
- A lone `break` right after an exit, like `case 1: return 1; break;`.
  It's a habit from C, where every `case` ends in one, and does no harm.

## Example

```monkey-c
function onUpdate(dc as Dc) as Void {
    drawBackground(dc);
    return;

    drawSteps(dc); // never runs
}

function label(value) {
    if (value == null) {
        return "--";
    } else {
        return value.toString();
    }

    return ""; // never runs
}
```

There's no fix, since the rule can't know whether the code or the exit is the
mistake.
