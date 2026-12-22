//! The lint rules, each called from [`crate::visit`] at the nodes it checks.
pub mod bool_comparison;
pub mod collapsible_if;
pub mod complex_function;
pub mod compound_assignment;
pub mod duplicate_case;
pub mod duplicate_dict_key;
pub mod empty_catch;
pub mod empty_if_else;
pub mod if_same_then_else;
pub mod ifs_same_cond;
pub mod invalid_directive;
pub mod lang_format_arguments;
pub mod local_shadows_member;
pub mod missing_type_annotation;
pub mod naming_convention;
pub mod needless_bool;
pub mod negated_comparison;
pub mod one_class_per_file;
pub mod redundant_else;
pub mod self_assignment;
pub mod string_equality;
pub mod super_initializer_call;
pub mod switch_fallthrough;
pub mod too_many_arguments;
pub mod unreachable_code;
pub mod unused_ignore;
pub mod unused_private_function;
pub mod unused_using;
pub mod unused_variable;

/// The settings of the rules that take any, each under its rule's name.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct RuleOptions {
    pub complex_function: complex_function::Options,
    pub too_many_arguments: too_many_arguments::Options,
}

/// A lint rule as presented to users, in `--list-rules` and in the rule documentation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Rule {
    pub name: &'static str,
    /// A short description, shown in the rules table of the documentation.
    pub summary: &'static str,
    pub fix: FixAvailability,
    pub group: Group,
}

/// What kind of finding a rule reports, and whether it runs without being asked for. Its name can
/// be used in place of listing its rules in the settings.
///
/// See [clippy's lint groups](https://doc.rust-lang.org/clippy/lints.html).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Group {
    Correctness,
    Suspicious,
    Style,
    Complexity,
    /// Opinionated or noisy rules that not every project agrees with.
    Pedantic,
    /// Rules that aren't finished, which move to another group once they are.
    Beta,
}

impl Group {
    pub const ALL: &[Self] = &[
        Self::Correctness,
        Self::Suspicious,
        Self::Style,
        Self::Complexity,
        Self::Pedantic,
        Self::Beta,
    ];

    pub fn name(self) -> &'static str {
        match self {
            Self::Correctness => "correctness",
            Self::Suspicious => "suspicious",
            Self::Style => "style",
            Self::Complexity => "complexity",
            Self::Pedantic => "pedantic",
            Self::Beta => "beta",
        }
    }

    pub fn enabled_by_default(self) -> bool {
        !matches!(self, Self::Pedantic | Self::Beta)
    }
}

/// Whether a rule's findings come with a fix, and whether `--fix` alone applies it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FixAvailability {
    Safe,
    /// Some or all of its fixes change what the code does, so they need `--unsafe-fixes`.
    Unsafe,
    None,
}

/// Every rule, in alphabetical order. The single source of truth for the
/// `--enable`/`--extend-enable`/`--disable` flags, their help listing and the rules table in the docs.
pub const ALL: &[Rule] = &[
    Rule {
        name: bool_comparison::RULE,
        summary: "Comparing with `true` or `false`",
        fix: FixAvailability::Unsafe,
        group: Group::Style,
    },
    Rule {
        name: collapsible_if::RULE_ELSE_IF,
        summary: "An `else` block that only contains an `if`",
        fix: FixAvailability::Safe,
        group: Group::Complexity,
    },
    Rule {
        name: collapsible_if::RULE_IF,
        summary: "An `if` that only contains another `if`",
        fix: FixAvailability::Safe,
        group: Group::Complexity,
    },
    Rule {
        name: complex_function::RULE,
        summary: "A function with a high cyclomatic complexity",
        fix: FixAvailability::None,
        group: Group::Pedantic,
    },
    Rule {
        name: compound_assignment::RULE,
        summary: "`x = x + n` instead of `x += n`",
        fix: FixAvailability::Safe,
        group: Group::Style,
    },
    Rule {
        name: duplicate_case::RULE,
        summary: "A `case` label repeated in the same `switch`",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: duplicate_dict_key::RULE,
        summary: "A key repeated in the same dictionary literal",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: empty_catch::RULE,
        summary: "A `catch` block with nothing in it",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
    Rule {
        name: empty_if_else::RULE,
        summary: "An `if` or `else` block with nothing in it",
        fix: FixAvailability::Safe,
        group: Group::Style,
    },
    Rule {
        name: if_same_then_else::RULE,
        summary: "An `if`/`else` or ternary whose branches are the same",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
    Rule {
        name: ifs_same_cond::RULE,
        summary: "Two branches of an `if` chain with the same condition",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: invalid_directive::RULE,
        summary: "A `rafiki:` comment that isn't a valid directive",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: lang_format_arguments::RULE,
        summary: "A `Lang.format` call whose placeholders don't match its arguments",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: local_shadows_member::RULE,
        summary: "A local with the same name as a member that's never set",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
    Rule {
        name: missing_type_annotation::RULE,
        summary: "A parameter, return type or member variable without a type",
        fix: FixAvailability::None,
        group: Group::Beta,
    },
    Rule {
        name: naming_convention::RULE,
        summary: "Names that don't follow Garmin's coding conventions",
        fix: FixAvailability::None,
        group: Group::Pedantic,
    },
    Rule {
        name: needless_bool::RULE,
        summary: "Returning `true` or `false` from a condition",
        fix: FixAvailability::Unsafe,
        group: Group::Complexity,
    },
    Rule {
        name: negated_comparison::RULE,
        summary: "`!(a == b)` instead of `a != b`",
        fix: FixAvailability::Safe,
        group: Group::Style,
    },
    Rule {
        name: one_class_per_file::RULE,
        summary: "More than one class in a file",
        fix: FixAvailability::None,
        group: Group::Pedantic,
    },
    Rule {
        name: redundant_else::RULE,
        summary: "An `else` after branches that all exit",
        fix: FixAvailability::Safe,
        group: Group::Style,
    },
    Rule {
        name: self_assignment::RULE,
        summary: "Assigning a variable to itself",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: string_equality::RULE,
        summary: "Comparing a String with `==` or `!=`",
        fix: FixAvailability::Unsafe,
        group: Group::Suspicious,
    },
    Rule {
        name: super_initializer_call::RULE,
        summary: "An `initialize` that doesn't call the parent's",
        fix: FixAvailability::None,
        group: Group::Correctness,
    },
    Rule {
        name: switch_fallthrough::RULE,
        summary: "A `case` that runs into the next one without `break`",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
    Rule {
        name: too_many_arguments::RULE,
        summary: "A function with more than 7 parameters",
        fix: FixAvailability::None,
        group: Group::Complexity,
    },
    Rule {
        name: unreachable_code::RULE,
        summary: "Statements that can never run",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
    Rule {
        name: unused_ignore::RULE,
        summary: "A rule in a `rafiki: ignore` comment with nothing to silence",
        fix: FixAvailability::Safe,
        group: Group::Style,
    },
    Rule {
        name: unused_private_function::RULE,
        summary: "A `private` function that's never used in its class",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
    Rule {
        name: unused_using::RULE,
        summary: "A `using` whose module is never used in the file",
        fix: FixAvailability::Safe,
        group: Group::Suspicious,
    },
    Rule {
        name: unused_variable::RULE,
        summary: "A local variable that's never read",
        fix: FixAvailability::None,
        group: Group::Suspicious,
    },
];

/// Every rule under the group it belongs to, for `--list-rules` and the help.
pub fn listing() -> String {
    let mut listing = String::new();

    for group in Group::ALL {
        let default = if group.enabled_by_default() {
            ""
        } else {
            " (off by default)"
        };
        listing.push_str(&format!("{}{default}:\n", group.name()));

        for rule in matching(group.name()) {
            listing.push_str(&format!("  {}\n", rule.name));
        }
    }

    listing
}

/// The rule in [`ALL`] called `name`.
pub fn find(name: &str) -> Option<&'static Rule> {
    ALL.iter().find(|rule| rule.name == name)
}

/// Whether `name` is one of the rules in [`ALL`].
pub fn exists(name: &str) -> bool {
    find(name).is_some()
}

/// The rules `name` stands for in the settings, where it's either a rule or a [`Group`]. Empty when
/// it's neither.
pub fn matching(name: &str) -> impl Iterator<Item = &'static Rule> {
    ALL.iter()
        .filter(move |rule| rule.name == name || rule.group.name() == name)
}

/// Whether `name` is a rule or a [`Group`].
pub fn exists_or_is_group(name: &str) -> bool {
    matching(name).next().is_some()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_rule_is_listed_under_its_group() {
        let listing = listing();

        assert!(listing.starts_with("correctness:\n  duplicate-case\n"));
        assert!(listing.contains("\npedantic (off by default):\n  complex-function\n"));

        for rule in ALL {
            let line = format!("  {}\n", rule.name);

            assert_eq!(listing.matches(&line).count(), 1, "{}", rule.name);
        }
    }

    #[test]
    fn every_group_has_rules_and_no_rule_shares_its_name() {
        for group in Group::ALL {
            assert!(exists_or_is_group(group.name()), "{group:?} is empty");
            assert!(!exists(group.name()), "{group:?} is also a rule");
        }
    }

    #[test]
    fn a_rule_name_matches_only_that_rule() {
        let names: Vec<&str> = matching("bool-comparison").map(|rule| rule.name).collect();

        assert_eq!(names, vec!["bool-comparison"]);
        assert_eq!(matching("nope").count(), 0);
    }
}
