// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <optional>
#include <string>
#include <string_view>

namespace devcpp {
enum class Severity { error, warning, note, info, include };

struct Diagnostic {
    std::string file;
    unsigned line;   // Zero means unavailable.
    unsigned column;
    Severity severity;
    std::string message;
    bool operator==(const Diagnostic&) const = default;
};

// Unrecognized input belongs in the raw build log.
std::optional<Diagnostic> parse_diagnostic(std::string_view input);
}
