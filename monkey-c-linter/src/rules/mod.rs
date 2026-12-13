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
    pub enabled_by_default: bool,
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
        enabled_by_default: true,
    },
    Rule {
        name: collapsible_if::RULE_ELSE_IF,
        summary: "An `else` block that only contains an `if`",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: collapsible_if::RULE_IF,
        summary: "An `if` that only contains another `if`",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: complex_function::RULE,
        summary: "A function with a high cyclomatic complexity",
        fix: FixAvailability::None,
        enabled_by_default: false,
    },
    Rule {
        name: compound_assignment::RULE,
        summary: "`x = x + n` instead of `x += n`",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: duplicate_case::RULE,
        summary: "A `case` label repeated in the same `switch`",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: duplicate_dict_key::RULE,
        summary: "A key repeated in the same dictionary literal",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: empty_catch::RULE,
        summary: "A `catch` block with nothing in it",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: empty_if_else::RULE,
        summary: "An `if` or `else` block with nothing in it",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: if_same_then_else::RULE,
        summary: "An `if`/`else` or ternary whose branches are the same",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: ifs_same_cond::RULE,
        summary: "Two branches of an `if` chain with the same condition",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: invalid_directive::RULE,
        summary: "A `rafiki:` comment that isn't a valid directive",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: lang_format_arguments::RULE,
        summary: "A `Lang.format` call whose placeholders don't match its arguments",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: local_shadows_member::RULE,
        summary: "A local with the same name as a member that's never set",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: missing_type_annotation::RULE,
        summary: "A parameter, return type or member variable without a type",
        fix: FixAvailability::None,
        enabled_by_default: false,
    },
    Rule {
        name: naming_convention::RULE,
        summary: "Names that don't follow Garmin's coding conventions",
        fix: FixAvailability::None,
        enabled_by_default: false,
    },
    Rule {
        name: needless_bool::RULE,
        summary: "Returning `true` or `false` from a condition",
        fix: FixAvailability::Unsafe,
        enabled_by_default: true,
    },
    Rule {
        name: negated_comparison::RULE,
        summary: "`!(a == b)` instead of `a != b`",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: one_class_per_file::RULE,
        summary: "More than one class in a file",
        fix: FixAvailability::None,
        enabled_by_default: false,
    },
    Rule {
        name: redundant_else::RULE,
        summary: "An `else` after branches that all exit",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: self_assignment::RULE,
        summary: "Assigning a variable to itself",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: string_equality::RULE,
        summary: "Comparing a String with `==` or `!=`",
        fix: FixAvailability::Unsafe,
        enabled_by_default: true,
    },
    Rule {
        name: super_initializer_call::RULE,
        summary: "An `initialize` that doesn't call the parent's",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: switch_fallthrough::RULE,
        summary: "A `case` that runs into the next one without `break`",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: too_many_arguments::RULE,
        summary: "A function with more than 7 parameters",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: unreachable_code::RULE,
        summary: "Statements that can never run",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: unused_ignore::RULE,
        summary: "A rule in a `rafiki: ignore` comment with nothing to silence",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: unused_private_function::RULE,
        summary: "A `private` function that's never used in its class",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
    Rule {
        name: unused_using::RULE,
        summary: "A `using` whose module is never used in the file",
        fix: FixAvailability::Safe,
        enabled_by_default: true,
    },
    Rule {
        name: unused_variable::RULE,
        summary: "A local variable that's never read",
        fix: FixAvailability::None,
        enabled_by_default: true,
    },
];

/// How `--list-rules` and the help name a rule, marking the ones that only run when asked for.
pub fn listing(rule: &Rule) -> String {
    if rule.enabled_by_default {
        rule.name.to_string()
    } else {
        format!("{} (off by default)", rule.name)
    }
}

/// The rule in [`ALL`] called `name`.
pub fn find(name: &str) -> Option<&'static Rule> {
    ALL.iter().find(|rule| rule.name == name)
}

/// Whether `name` is one of the rules in [`ALL`].
pub fn exists(name: &str) -> bool {
    find(name).is_some()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn listing_marks_rules_that_are_off_by_default() {
        let rule = Rule {
            name: "noisy",
            summary: "",
            fix: FixAvailability::None,
            enabled_by_default: false,
        };

        assert_eq!(listing(&rule), "noisy (off by default)");
        assert_eq!(listing(&ALL[0]), ALL[0].name);
    }
}
