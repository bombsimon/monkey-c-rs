# Rules

Each rule has a page explaining what it looks for, what it leaves alone and why
it exists. The examples show the code after `rafiki lint --fix` followed by
`rafiki fmt`.

The Fix column says whether `--fix` applies a rule's fixes. Unsafe ones change
what the code does, and only run with
[`--unsafe-fixes`](../../linter#unsafe-fixes).

<!-- begin rules -->
| Rule                                                   | Flags                                                             | Fix    | Default |
| ------------------------------------------------------ | ----------------------------------------------------------------- | ------ | ------- |
| [`bool-comparison`](./bool-comparison)                 | Comparing with `true` or `false`                                  | Unsafe | On      |
| [`collapsible-else-if`](./collapsible-else-if)         | An `else` block that only contains an `if`                        | Safe   | On      |
| [`collapsible-if`](./collapsible-if)                   | An `if` that only contains another `if`                           | Safe   | On      |
| [`complex-function`](./complex-function)               | A function with a high cyclomatic complexity                      | None   | Off     |
| [`compound-assignment`](./compound-assignment)         | `x = x + n` instead of `x += n`                                   | Safe   | On      |
| [`duplicate-case`](./duplicate-case)                   | A `case` label repeated in the same `switch`                      | None   | On      |
| [`duplicate-dict-key`](./duplicate-dict-key)           | A key repeated in the same dictionary literal                     | None   | On      |
| [`empty-catch`](./empty-catch)                         | A `catch` block with nothing in it                                | None   | On      |
| [`empty-if-else`](./empty-if-else)                     | An `if` or `else` block with nothing in it                        | Safe   | On      |
| [`if-same-then-else`](./if-same-then-else)             | An `if`/`else` or ternary whose branches are the same             | None   | On      |
| [`ifs-same-cond`](./ifs-same-cond)                     | Two branches of an `if` chain with the same condition             | None   | On      |
| [`invalid-directive`](./invalid-directive)             | A `rafiki:` comment that isn't a valid directive                  | None   | On      |
| [`lang-format-arguments`](./lang-format-arguments)     | A `Lang.format` call whose placeholders don't match its arguments | None   | On      |
| [`local-shadows-member`](./local-shadows-member)       | A local with the same name as a member that's never set           | None   | On      |
| [`missing-type-annotation`](./missing-type-annotation) | A parameter, return type or member variable without a type        | None   | Off     |
| [`naming-convention`](./naming-convention)             | Names that don't follow Garmin's coding conventions               | None   | Off     |
| [`needless-bool`](./needless-bool)                     | Returning `true` or `false` from a condition                      | Unsafe | On      |
| [`negated-comparison`](./negated-comparison)           | `!(a == b)` instead of `a != b`                                   | Safe   | On      |
| [`one-class-per-file`](./one-class-per-file)           | More than one class in a file                                     | None   | Off     |
| [`redundant-else`](./redundant-else)                   | An `else` after branches that all exit                            | Safe   | On      |
| [`self-assignment`](./self-assignment)                 | Assigning a variable to itself                                    | None   | On      |
| [`string-equality`](./string-equality)                 | Comparing a String with `==` or `!=`                              | Unsafe | On      |
| [`super-initializer-call`](./super-initializer-call)   | An `initialize` that doesn't call the parent's                    | None   | On      |
| [`switch-fallthrough`](./switch-fallthrough)           | A `case` that runs into the next one without `break`              | None   | On      |
| [`too-many-arguments`](./too-many-arguments)           | A function with more than 7 parameters                            | None   | On      |
| [`unreachable-code`](./unreachable-code)               | Statements that can never run                                     | None   | On      |
| [`unused-ignore`](./unused-ignore)                     | A rule in a `rafiki: ignore` comment with nothing to silence      | Safe   | On      |
| [`unused-private-function`](./unused-private-function) | A `private` function that's never used in its class               | None   | On      |
| [`unused-using`](./unused-using)                       | A `using` whose module is never used in the file                  | Safe   | On      |
| [`unused-variable`](./unused-variable)                 | A local variable that's never read                                | None   | On      |
<!-- end rules -->
