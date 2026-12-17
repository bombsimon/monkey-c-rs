# VS Code

Install the [rafiki extension][marketplace] from the Visual Studio Marketplace,
or from [Open VSX][open-vsx] for editors like VSCodium and Cursor. Open a `.mc`
file and diagnostics show up as you edit.

The extension downloads the latest `rafiki` release for your platform the first
time and checks for a new one once a day, so nothing has to be installed or
added to your `PATH`. To use a `rafiki` you installed yourself, set
`rafiki.path`. Settings are read from the project's `rafiki.toml`.

It's meant to run next to [Garmin's Monkey C extension][garmin], which provides
syntax highlighting, building and code navigation.

## Using it with Prettier Monkey C

[Prettier Monkey C][prettier-extension] also formats `.mc` files, with the
[Prettier plugin][prettier-plugin] behind it. If you keep it installed for its
optimizer, analysis or other features, set `rafiki` as the formatter for
Monkey C so the two don't compete:

```jsonc
"[monkeyc]": {
  "editor.defaultFormatter": "ssawert.rafiki"
}
```

The extension sets this default itself, but a formatter you or the project chose
in your settings takes precedence over it. Prettier Monkey C's other features
keep working. See [Differences from Prettier](../../formatter/prettier) for how
the output differs.

## Format and fix on save

The extension makes itself the default formatter for Monkey C, but formatting
and fixing on save are off until you turn them on:

```jsonc
"[monkeyc]": {
  "editor.formatOnSave": true,
  "editor.codeActionsOnSave": {
    "source.fixAll": "explicit"
  }
}
```

Only safe fixes are applied on save, and the result is formatted afterwards.

## Settings

| Setting               | Default  | Does                                                    |
| --------------------- | -------- | ------------------------------------------------------- |
| `rafiki.path`         | `""`     | Runs this `rafiki` binary instead of downloading one    |
| `rafiki.version`      | `latest` | The release to download, like `0.4.2`                   |
| `rafiki.config`       | `""`     | Uses this `rafiki.toml` instead of discovering one      |
| `rafiki.trace.server` | `off`    | Logs the messages between VS Code and the server        |

The server restarts by itself when a `rafiki.toml` in the workspace or one of
these settings changes. After editing a file outside the workspace, like
`~/rafiki.toml`, run **rafiki: Restart Language Server**.

The [extension's README][readme] covers the rest.

[garmin]: https://marketplace.visualstudio.com/items?itemName=garmin.monkey-c
[marketplace]: https://marketplace.visualstudio.com/items?itemName=ssawert.rafiki
[open-vsx]: https://open-vsx.org/extension/ssawert/rafiki
[prettier-extension]: https://marketplace.visualstudio.com/items?itemName=markw65.prettier-extension-monkeyc
[prettier-plugin]: https://github.com/markw65/prettier-plugin-monkeyc
[readme]: https://github.com/bombsimon/rafiki-vscode#readme
