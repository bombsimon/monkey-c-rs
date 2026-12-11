# `self-assignment`

Flags assigning a variable or member to itself.

## Why

`x = x;` does nothing, so it's either leftover code or a mistake. The usual
mistake is an `initialize` whose parameter has the same name as a member.
Inside the function the name refers to the parameter, so the parameter is
assigned to itself and the member is never set. Nothing fails until the member
is read and turns out to be `null`.

## What it flags

An `=` assignment where the target and the value are the same name or the same
member path, like `x = x;`, `me.x = me.x;` or `a.b = a.b;`. Parentheses don't
matter, so `x = (x);` is flagged too, and `me` and `self` count as the same,
since both refer to the current instance.

When the name is a parameter and the class declares a member with the same
name, the message suggests `me.x = x`. Members inherited from a parent class
can't be seen, so those get the plain message.

## What it leaves alone

- `me.x = x;` and `self.x = x;`, the correct way to set a member from a
  parameter.
- Compound assignments like `x += x;`, which change the value.
- Indexing like `a[i] = a[i];`, since the index could have side effects.
- Paths through a call, like `foo().x = foo().x;`.

## Example

```monkey-c
// Before
class APIRequest {
    var stopsEndpoint;

    function initialize(stopsEndpoint) {
        stopsEndpoint = stopsEndpoint;
    }
}

// After
class APIRequest {
    var stopsEndpoint;

    function initialize(stopsEndpoint) {
        me.stopsEndpoint = stopsEndpoint;
    }
}
```

There's no fix, since deleting the line would hide the mistake and the intended
code depends on what the author meant.
