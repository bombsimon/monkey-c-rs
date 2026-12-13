# `local-shadows-member`

Flags a local with the same name as a member of its class, when that member is
never set.

## Why

`var mView = new MainView();` inside a method creates a new local, even if the
class has an `mView` member. The member stays `null`, and whatever reads it
later silently does nothing.

## What it flags

A `var` inside a method with the same name as a `var` member of the class, when
that member has no initializer and no method in the class assigns it. Setting
the member counts in any form, like `mView = …`, `me.mView = …`,
`self.mView = …`, `mView += …` or `mView++`.

An assignment to the bare name in a method that has a parameter with that name,
or after a local with that name is declared, sets the parameter or local, so it
doesn't count as setting the member. Before the local's `var`, the name still
means the member.

## What it leaves alone

- Locals reusing a member's name when the member is set somewhere in the class.
- Members with an initializer, and `const` members.
- Inherited members, since the parent class usually lives in another file.
- Parameters with a member's name, since SDK callbacks have fixed signatures.

Only the class itself is checked, so a member that's only set from outside the
class, like `app.mView = …`, is still flagged.

## Example

```monkey-c
// Before
class WeatherApp extends Application.AppBase {
    var mView;

    function onSettingsChanged() as Void {
        if (mView != null) {
            mView.reload(); // never runs
        }
    }

    function getInitialView() {
        var mView = new WeatherView();

        return [mView];
    }
}

// After
class WeatherApp extends Application.AppBase {
    var mView;

    function onSettingsChanged() as Void {
        if (mView != null) {
            mView.reload();
        }
    }

    function getInitialView() {
        mView = new WeatherView();

        return [mView];
    }
}
```

There's no fix. Dropping `var` is usually what was meant, but it changes what
the code does, so that's left to the author.
