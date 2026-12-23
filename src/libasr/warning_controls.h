#ifndef LIBASR_WARNING_CONTROLS_H
#define LIBASR_WARNING_CONTROLS_H

#include <string>
#include <utility>
#include <vector>

namespace LCompilers {

// A named warning that `--warnings=<name>` and the related options select.
// Warnings without a name only follow the global options and the `all`
// group.
enum class WarningName {
    Unnamed,
    ImplicitSave,
    DeprecatedOption,
};

enum class WarningControlKind {
    Show,     // --warnings[=selector]
    Hide,     // --no-warnings[=selector]
    Error,    // --warnings-as-errors[=selector]
    NoError,  // --no-warnings-as-errors[=selector]
};

// One warning option in command line order. An empty selector is the
// global form of the option.
struct WarningControl {
    WarningControlKind kind;
    std::string selector;
};

struct WarningInfo {
    WarningName name;
    const char *selector;
    const char *description;
};

inline const std::vector<WarningInfo> &warning_infos() {
    static const std::vector<WarningInfo> infos = {
        {WarningName::ImplicitSave, "implicit-save",
            "a variable is initialized in its declaration and therefore "
            "has the save attribute implicitly"},
        {WarningName::DeprecatedOption, "deprecated-option",
            "a temporary compatibility spelling of a command line option is "
            "used; some spellings are reported only when this warning is "
            "requested explicitly"},
    };
    return infos;
}

struct WarningGroupInfo {
    const char *selector;
    const char *description;
    std::vector<WarningName> members;
};

inline const std::vector<WarningGroupInfo> &warning_groups() {
    static const std::vector<WarningGroupInfo> groups = {
        {"all", "every warning, including the ones that are off by default",
            {WarningName::Unnamed, WarningName::ImplicitSave,
                WarningName::DeprecatedOption}},
        {"extra", "the warnings that are off by default in some cases",
            {WarningName::DeprecatedOption}},
    };
    return groups;
}

inline std::string warning_selector(WarningName name) {
    for (const WarningInfo &info : warning_infos()) {
        if (info.name == name) return info.selector;
    }
    return "";
}

inline bool is_warning_selector(const std::string &selector) {
    for (const WarningInfo &info : warning_infos()) {
        if (selector == info.selector) return true;
    }
    for (const WarningGroupInfo &group : warning_groups()) {
        if (selector == group.selector) return true;
    }
    return false;
}

// How specifically `selector` names the warning `name`: 3 for its own
// name, 2 for a group that contains it, 1 for the global form and 0 if the
// selector does not apply.
inline int warning_selector_specificity(const std::string &selector,
        WarningName name) {
    if (selector.empty()) return 1;
    if (name != WarningName::Unnamed && selector == warning_selector(name)) {
        return 3;
    }
    for (const WarningGroupInfo &group : warning_groups()) {
        if (selector != group.selector) continue;
        for (WarningName member : group.members) {
            if (member == name) return 2;
        }
    }
    return 0;
}

// The last control of `kind_on` or `kind_off` at the highest specificity
// for `name`: 1 for `kind_on`, -1 for `kind_off` and 0 if there is none.
// The second element is the specificity of that control.
inline std::pair<int, int> resolve_warning_control(
        const std::vector<WarningControl> &controls, WarningName name,
        WarningControlKind kind_on, WarningControlKind kind_off) {
    int best = 0;
    int result = 0;
    for (const WarningControl &control : controls) {
        if (control.kind != kind_on && control.kind != kind_off) continue;
        int specificity = warning_selector_specificity(control.selector, name);
        if (specificity == 0 || specificity < best) continue;
        best = specificity;
        result = control.kind == kind_on ? 1 : -1;
    }
    return {result, best};
}

// Whether a warning is reported. The global `--warnings` restores the
// default of each warning, while a name or group enables it.
inline bool warning_enabled(const std::vector<WarningControl> &controls,
        WarningName name, bool default_enabled) {
    std::pair<int, int> r = resolve_warning_control(controls, name,
        WarningControlKind::Show, WarningControlKind::Hide);
    if (r.first == 0) return default_enabled;
    if (r.first < 0) return false;
    return r.second == 1 ? default_enabled : true;
}

// Whether a reported warning is an error.
inline bool warning_is_error(const std::vector<WarningControl> &controls,
        WarningName name) {
    return resolve_warning_control(controls, name,
        WarningControlKind::Error, WarningControlKind::NoError).first > 0;
}

// The option shown with a warning that is reported: `[--warnings=name]`
// or, for an error, `[--warnings-as-errors=name]`.
inline std::string warning_option_suffix(WarningName name, bool error) {
    std::string selector = warning_selector(name);
    if (error) {
        return selector.empty() ? " [--warnings-as-errors]"
            : " [--warnings-as-errors=" + selector + "]";
    }
    return selector.empty() ? "" : " [--warnings=" + selector + "]";
}

} // namespace LCompilers

#endif // LIBASR_WARNING_CONTROLS_H
