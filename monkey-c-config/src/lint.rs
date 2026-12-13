use monkey_c_linter::rules::{self, RuleOptions};
use serde::Deserialize;

use std::collections::BTreeMap;

/// The name that stands for every rule in `enable` and `extend-enable`, opt-in ones included.
pub const ALL_RULES: &str = "all";

/// Which lint rules run and which fixes apply, resolved. An empty `enable` means the rules that
/// are on by default, a non-empty one is an allowlist. `extend-enable` adds to either, and
/// `disable` always subtracts, so a rule named in both is silenced.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LintSettings {
    pub enable: Vec<String>,
    pub extend_enable: Vec<String>,
    pub disable: Vec<String>,
    pub unsafe_fixes: bool,
    pub options: RuleOptions,
}

impl LintSettings {
    /// Overlay the keys `config` sets. A list given by a higher-priority layer
    /// replaces the lower one rather than extending it, so a CLI `--disable`
    /// gives the exact set the user asked for instead of the file's plus theirs.
    /// `extend-enable` is the exception, as adding to what's below is its point. A new `enable`
    /// drops what lower layers extended, so `--enable` runs exactly the rules it names.
    pub fn with_overrides(mut self, config: &LintConfig) -> Self {
        if let Some(enable) = &config.enable {
            self.enable = enable.clone();
            self.extend_enable.clear();
        }

        if let Some(extend_enable) = &config.extend_enable {
            self.extend_enable.extend(extend_enable.iter().cloned());
        }

        if let Some(disable) = &config.disable {
            self.disable = disable.clone();
        }

        if let Some(unsafe_fixes) = config.unsafe_fixes {
            self.unsafe_fixes = unsafe_fixes;
        }

        if let Some(max_parameters) = config
            .too_many_arguments
            .as_ref()
            .and_then(|rule| rule.max_parameters)
        {
            self.options.too_many_arguments.max_parameters = max_parameters;
        }

        if let Some(max_complexity) = config
            .complex_function
            .as_ref()
            .and_then(|rule| rule.max_complexity)
        {
            self.options.complex_function.max_complexity = max_complexity;
        }

        self
    }

    /// Whether `rule` runs under these settings.
    pub fn selects(&self, rule: &str) -> bool {
        let enabled_by_default = rules::find(rule).is_some_and(|rule| rule.enabled_by_default);

        self.selects_with_default(rule, enabled_by_default)
    }

    fn selects_with_default(&self, rule: &str, enabled_by_default: bool) -> bool {
        let names = |list: &[String]| list.iter().any(|name| name == rule || name == ALL_RULES);

        let enabled = if self.enable.is_empty() {
            enabled_by_default
        } else {
            names(&self.enable)
        };
        let disabled = self.disable.iter().any(|name| name == rule);

        (enabled || names(&self.extend_enable)) && !disabled
    }

    /// Every rule name mentioned, for validation against the linter's real rule
    /// list — a misspelled name in `enable` would otherwise silently silence
    /// every rule. [`ALL_RULES`] is left out where it's allowed.
    pub fn named_rules(&self) -> impl Iterator<Item = &str> {
        self.enable
            .iter()
            .chain(self.extend_enable.iter())
            .map(String::as_str)
            .filter(|name| *name != ALL_RULES)
            .chain(self.disable.iter().map(String::as_str))
    }

    /// Drop the rule names `keep` rejects, leaving [`ALL_RULES`] where it's allowed.
    pub fn retain_rules(&mut self, keep: impl Fn(&str) -> bool) {
        let keep_enabled = |name: &String| name == ALL_RULES || keep(name);

        self.enable.retain(keep_enabled);
        self.extend_enable.retain(keep_enabled);
        self.disable.retain(|name| keep(name));
    }
}

/// The `[lint]` table, and the shape of the CLI's `--enable`/`--extend-enable`/`--disable`.
///
/// `exclude` and `per-file-ignores` only come from the file, and are read through
/// [`PathRules`](crate::PathRules) since they depend on where the file is.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct LintConfig {
    pub enable: Option<Vec<String>>,
    pub extend_enable: Option<Vec<String>>,
    pub disable: Option<Vec<String>>,
    pub exclude: Option<Vec<String>>,
    pub per_file_ignores: Option<BTreeMap<String, Vec<String>>>,
    pub unsafe_fixes: Option<bool>,
    pub too_many_arguments: Option<TooManyArgumentsConfig>,
    pub complex_function: Option<ComplexFunctionConfig>,
}

/// The `[lint.too-many-arguments]` table.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct TooManyArgumentsConfig {
    pub max_parameters: Option<usize>,
}

/// The `[lint.complex-function]` table.
#[derive(Debug, Clone, Default, PartialEq, Eq, Deserialize)]
#[serde(deny_unknown_fields, rename_all = "kebab-case")]
pub struct ComplexFunctionConfig {
    pub max_complexity: Option<usize>,
}

impl LintConfig {
    /// Every rule name in `per-file-ignores`, for the same validation as
    /// [`LintSettings::named_rules`].
    pub fn per_file_rules(&self) -> impl Iterator<Item = &str> {
        self.per_file_ignores
            .iter()
            .flat_map(BTreeMap::values)
            .flatten()
            .map(String::as_str)
    }

    /// A layer from CLI list flags, where "not given" is an empty list rather
    /// than `None`. Empty lists must not overlay, or passing neither flag would
    /// wipe the file's selection.
    pub fn from_flags(enable: &[String], extend_enable: &[String], disable: &[String]) -> Self {
        Self {
            enable: (!enable.is_empty()).then(|| enable.to_vec()),
            extend_enable: (!extend_enable.is_empty()).then(|| extend_enable.to_vec()),
            disable: (!disable.is_empty()).then(|| disable.to_vec()),
            ..Self::default()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn settings(enable: &[&str], disable: &[&str]) -> LintSettings {
        LintSettings {
            enable: enable.iter().map(|s| s.to_string()).collect(),
            disable: disable.iter().map(|s| s.to_string()).collect(),
            ..LintSettings::default()
        }
    }

    #[test]
    fn enable_is_an_allowlist_and_disable_subtracts() {
        assert!(settings(&[], &[]).selects("bool-comparison"));

        let enabled = settings(&["bool-comparison"], &[]);
        assert!(enabled.selects("bool-comparison"));
        assert!(!enabled.selects("naming-convention"));

        let disabled = settings(&[], &["bool-comparison"]);
        assert!(!disabled.selects("bool-comparison"));
        assert!(disabled.selects("compound-assignment"));

        let both = settings(&["bool-comparison"], &["bool-comparison"]);
        assert!(!both.selects("bool-comparison"));
    }

    #[test]
    fn a_flag_list_replaces_the_files_list() {
        let file = LintConfig {
            disable: Some(vec!["bool-comparison".to_string()]),
            ..LintConfig::default()
        };
        let flags = LintConfig::from_flags(&[], &[], &["naming-convention".to_string()]);

        let resolved = LintSettings::default()
            .with_overrides(&file)
            .with_overrides(&flags);

        assert!(resolved.selects("bool-comparison"));
        assert!(!resolved.selects("naming-convention"));
    }

    #[test]
    fn absent_flags_keep_the_files_selection() {
        let file = LintConfig {
            disable: Some(vec!["bool-comparison".to_string()]),
            ..LintConfig::default()
        };

        let resolved = LintSettings::default()
            .with_overrides(&file)
            .with_overrides(&LintConfig::from_flags(&[], &[], &[]));

        assert!(!resolved.selects("bool-comparison"));
    }

    #[test]
    fn unsafe_fixes_are_off_unless_a_layer_turns_them_on() {
        assert!(!LintSettings::default().unsafe_fixes);

        let file = LintConfig {
            unsafe_fixes: Some(true),
            ..LintConfig::default()
        };
        let flags = LintConfig {
            unsafe_fixes: Some(false),
            ..LintConfig::default()
        };

        let from_file = LintSettings::default().with_overrides(&file);
        assert!(from_file.unsafe_fixes);
        assert!(!from_file.with_overrides(&flags).unsafe_fixes);

        let without_flags = LintSettings::default()
            .with_overrides(&file)
            .with_overrides(&LintConfig::default());
        assert!(without_flags.unsafe_fixes);
    }

    fn extended(names: &[&str]) -> LintConfig {
        LintConfig {
            extend_enable: Some(names.iter().map(|s| s.to_string()).collect()),
            ..LintConfig::default()
        }
    }

    #[test]
    fn an_empty_enable_runs_only_the_default_rules() {
        let settings = LintSettings::default();

        assert!(!settings.selects_with_default("noisy", false));
        assert!(settings.selects_with_default("quiet", true));
    }

    #[test]
    fn extend_enable_adds_to_the_default_rules() {
        let settings = LintSettings::default().with_overrides(&extended(&["noisy"]));

        assert!(settings.selects_with_default("noisy", false));
        assert!(settings.selects_with_default("quiet", true));
        assert!(!settings.selects_with_default("other-noisy", false));
    }

    #[test]
    fn extend_enable_adds_to_an_allowlist() {
        let file = LintConfig {
            enable: Some(vec!["quiet".to_string()]),
            extend_enable: Some(vec!["noisy".to_string()]),
            ..LintConfig::default()
        };
        let settings = LintSettings::default().with_overrides(&file);

        assert!(settings.selects_with_default("quiet", true));
        assert!(settings.selects_with_default("noisy", false));
        assert!(!settings.selects_with_default("other-quiet", true));
    }

    #[test]
    fn all_turns_on_every_rule() {
        let settings = settings(&[ALL_RULES], &[]);

        assert!(settings.selects_with_default("noisy", false));
        assert!(settings.selects_with_default("quiet", true));

        let extended = LintSettings::default().with_overrides(&extended(&[ALL_RULES]));
        assert!(extended.selects_with_default("noisy", false));
    }

    #[test]
    fn disable_beats_extend_enable() {
        let file = LintConfig {
            extend_enable: Some(vec!["noisy".to_string()]),
            disable: Some(vec!["noisy".to_string()]),
            ..LintConfig::default()
        };
        let settings = LintSettings::default().with_overrides(&file);

        assert!(!settings.selects_with_default("noisy", false));
    }

    #[test]
    fn extend_enable_flags_add_to_the_files() {
        let flags = LintConfig::from_flags(&[], &["second".to_string()], &[]);
        let settings = LintSettings::default()
            .with_overrides(&extended(&["first"]))
            .with_overrides(&flags);

        assert!(settings.selects_with_default("first", false));
        assert!(settings.selects_with_default("second", false));
    }

    #[test]
    fn an_enable_flag_drops_the_files_extensions() {
        let flags = LintConfig::from_flags(&["quiet".to_string()], &[], &[]);
        let settings = LintSettings::default()
            .with_overrides(&extended(&["noisy"]))
            .with_overrides(&flags);

        assert!(settings.selects_with_default("quiet", true));
        assert!(!settings.selects_with_default("noisy", false));
    }

    #[test]
    fn rule_tables_set_their_rules_options() {
        let config: LintConfig = toml::from_str(
            "[too-many-arguments]\nmax-parameters = 5\n\n[complex-function]\nmax-complexity = 15\n",
        )
        .expect("config parses");
        let settings = LintSettings::default().with_overrides(&config);

        assert_eq!(settings.options.too_many_arguments.max_parameters, 5);
        assert_eq!(settings.options.complex_function.max_complexity, 15);
    }

    #[test]
    fn rules_keep_their_default_options_without_a_table() {
        let settings = LintSettings::default().with_overrides(&LintConfig::default());

        assert_eq!(settings.options, RuleOptions::default());
    }

    #[test]
    fn unknown_keys_in_a_rule_table_are_errors() {
        let error = toml::from_str::<LintConfig>("[too-many-arguments]\nmax-args = 5\n")
            .expect_err("rejected");

        assert!(error.to_string().contains("max-args"), "{error}");
    }

    #[test]
    fn named_rules_covers_every_list_but_all() {
        let settings = LintSettings {
            enable: vec!["a".to_string(), ALL_RULES.to_string()],
            extend_enable: vec!["b".to_string(), ALL_RULES.to_string()],
            disable: vec!["c".to_string(), ALL_RULES.to_string()],
            ..LintSettings::default()
        };

        assert_eq!(
            settings.named_rules().collect::<Vec<_>>(),
            vec!["a", "b", "c", ALL_RULES]
        );
    }

    #[test]
    fn retain_rules_keeps_all_where_it_is_allowed() {
        let mut settings = LintSettings {
            enable: vec!["a".to_string(), ALL_RULES.to_string()],
            extend_enable: vec!["b".to_string(), ALL_RULES.to_string()],
            disable: vec!["c".to_string(), ALL_RULES.to_string()],
            ..LintSettings::default()
        };
        settings.retain_rules(|_| false);

        assert_eq!(settings.enable, vec![ALL_RULES]);
        assert_eq!(settings.extend_enable, vec![ALL_RULES]);
        assert!(settings.disable.is_empty());
    }
}
