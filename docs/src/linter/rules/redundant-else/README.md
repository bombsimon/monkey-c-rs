# `redundant-else`

Flags an `else` after branches that always end with `return`, `throw`, `break`
or `continue`.

## Why

When the `if` branch always leaves, the `else` only adds nesting. Dropping it
keeps the main path to the left and makes early returns easier to follow.

## What it flags

The final `else` of an `if` chain, when every branch before it ends with
`return`, `throw`, `break` or `continue`. No branch can then fall through to
after the chain, so the `else` body can follow it instead.

The fix removes the `else` and its braces, which moves the body after the
chain. The body keeps its indentation, so run `rafiki fmt` after fixing. It's
left out, and the finding only reported, when:

- The `else` declares a `var`, since moving it out of the block widens its
  scope.
- A comment sits between the `}` and the `else`, since it would be lost.

## What it leaves alone

- Branches that only exit some of the time, like a `return` inside a nested
  `if`.
- A chain where any branch before the `else` doesn't exit, since that branch
  would then also run the moved body.
- An `else if`, which stays part of its chain. A chain reads as one set of
  cases, so splitting it is left to taste.

## Example

```monkey-c
// Before
if (data == null) {
    return "--";
} else {
    return data.format("%d");
}

// After
if (data == null) {
    return "--";
}

return data.format("%d");
```

It works the same for a longer chain, which stays as it is:

```monkey-c
// Before
if (a) {
    return 1;
} else if (b) {
    return 2;
} else {
    g();
}

// After
if (a) {
    return 1;
} else if (b) {
    return 2;
}

g();
```
