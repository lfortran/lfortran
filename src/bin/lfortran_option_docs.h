#pragma once

#include <iosfwd>
#include <string>
#include <vector>

#ifndef CLI11_HAS_FILESYSTEM
#define CLI11_HAS_FILESYSTEM 0
#endif // CLI11_HAS_FILESYSTEM
#include <bin/CLI11.hpp>

namespace LCompilers::CommandLineInterface {

    struct DeprecatedOptionDoc {
        const char *old_spelling;
        const char *replacement;
        bool warns_by_default;
    };

    // Canonical lookup key for a CLI11 option (e.g. "--fast", "-O", "-h").
    std::string canonical_option_key(const CLI::Option *opt);

    // Return the Markdown long description for a canonical option key, or
    // nullptr if none is registered.
    const char *get_option_long_doc(const std::string &canonical_name);

    // Return all registered canonical option keys (for orphan checking in tests).
    std::vector<std::string> get_all_documented_option_keys();

    // Return the canonical list of deprecated/legacy compatibility spellings.
    const std::vector<DeprecatedOptionDoc> &get_deprecated_option_docs();

    // Return true if `opt` supports `--no-<flag>` negation (either via
    // `!--no-<flag>` or for `--warnings` / `--warnings-as-errors`).
    bool option_supports_no_negation(const CLI::Option *opt);

    // Format a single option's full documentation for an 80-column terminal.
    std::string format_option_help_terminal(const CLI::App &app,
                                            const CLI::Option *opt,
                                            std::size_t width = 80);

    // Find a visible option matching a user query such as "fast", "--fast",
    // "-O", "O", "no-bounds-check", etc. Returns nullptr if not found.
    const CLI::Option *find_option_for_help(const CLI::App &app,
                                            const std::string &query);

    // Dump all CLI groups, options (short + long descriptions), subcommands,
    // warning selectors/groups, and deprecated options as JSON to `out`.
    void dump_cli_docs_json(const CLI::App &app, std::ostream &out);

} // namespace LCompilers::CommandLineInterface
