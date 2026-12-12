# `too-many-arguments`

Flags a function with more than 7 parameters, or the limit you set.

## Why

Long parameter lists are hard to call correctly, since arguments are only
matched by position. Grouping related values in a class or dictionary usually
reads better.

## What it flags

Function declarations with more than 7 parameters, the same limit as `clippy`.
Change it with
[`max-parameters`](../../../configuration/settings#too-many-arguments-max-parameters):

```toml
[lint.too-many-arguments]
max-parameters = 5
```

## What it leaves alone

Calls, since the rule reports the declaration once instead of every call site.

## Example

```monkey-c
// Flagged
function drawGauge(dc, x, y, radius, width, value, max, color) as Void {}

// Fine
function drawGauge(dc as Dc, gauge as Gauge) as Void {}
```

There's no fix, since how to group the parameters is up to the author.
