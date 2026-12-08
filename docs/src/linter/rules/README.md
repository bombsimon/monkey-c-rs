# Rules

Each rule has a page explaining what it looks for, what it leaves alone and why
it exists. The examples show the code after `rafiki lint --fix` followed by
`rafiki fmt`.

<!-- begin rules -->
| Rule                                                 | Flags                                                        | Fix | Default |
| ---------------------------------------------------- | ------------------------------------------------------------ | --- | ------- |
| [`bool-comparison`](./bool-comparison)               | Comparing with `true` or `false`                             | Yes | On      |
| [`collapsible-else-if`](./collapsible-else-if)       | An `else` block that only contains an `if`                   | Yes | On      |
| [`collapsible-if`](./collapsible-if)                 | An `if` that only contains another `if`                      | Yes | On      |
| [`compound-assignment`](./compound-assignment)       | `x = x + n` instead of `x += n`                              | Yes | On      |
| [`ifs-same-cond`](./ifs-same-cond)                   | Two branches of an `if` chain with the same condition        | No  | On      |
| [`invalid-directive`](./invalid-directive)           | A `rafiki:` comment that isn't a valid directive             | No  | On      |
| [`naming-convention`](./naming-convention)           | Names that don't follow Garmin's coding conventions          | No  | On      |
| [`one-class-per-file`](./one-class-per-file)         | More than one class in a file                                | No  | On      |
| [`super-initializer-call`](./super-initializer-call) | An `initialize` that doesn't call the parent's               | No  | On      |
| [`unused-ignore`](./unused-ignore)                   | A rule in a `rafiki: ignore` comment with nothing to silence | Yes | On      |
<!-- end rules -->
