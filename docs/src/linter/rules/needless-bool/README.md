# `needless-bool`

Flags returning `true` or `false` based on a condition, which can return the
condition itself.

## Why

`if (count > 0) { return true; } else { return false; }` is a long way of
writing `return count > 0;`. The branches only repeat what the condition
already says.

## What it flags

| Code                                                 | Written as     |
| ---------------------------------------------------- | -------------- |
| `if (c) { return true; } else { return false; }`     | `return c;`    |
| `if (c) { return true; } return false;`              | `return c;`    |
| `c ? true : false`                                   | `c`            |
| The same with `true` and `false` swapped             | `!c`           |

When the fix negates a comparison, it adds parentheses so the `!` applies to
all of it: `a < b ? false : true` becomes `!(a < b)`. The fix is left out, and
the finding only reported, when a comment sits outside the condition, since it
would be lost.

## Fix safety

The fix is safe when the condition is always a `Boolean`: a comparison,
`instanceof`, `has`, or `&&`, `||` and `!` over those.

Any other condition in an `if`, like `foo` or `a && b`, gets an
[unsafe](../../../linter#unsafe-fixes) fix. Monkey C treats a non-null object as
true and `&&` returns one of its operands, so `return foo;` hands back the value
itself rather than `true` or `false`, and `null` instead of `false`.

## What it leaves alone

- A condition that may not be a `Boolean` when `true` and `false` are swapped,
  since what `!` does to a value depends on its type.
- A ternary whose condition may not be a `Boolean`, like `obj ? true : false`,
  which is how a value is turned into a `Boolean` on purpose.
- An `else if` chain, and branches that do anything besides `return`.

## Example

```monkey-c
// Before
if (count > 0) {
    return true;
} else {
    return false;
}

var isEmpty = items.size() == 0 ? true : false;

// After
return count > 0;

var isEmpty = items.size() == 0;
```
