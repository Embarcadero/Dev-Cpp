// SPDX-License-Identifier: GPL-2.0-or-later
// Adapted from Source/Compiler.pas, TCompiler.ProcessOutput.
// Original copyright (c) 2004 Bloodshed Software.
#include "diagnostic.hpp"
#include <charconv>

namespace devcpp {
namespace {
using View = std::string_view;

bool consume(View& text, View prefix) {
    if (!text.starts_with(prefix)) return false;
    text.remove_prefix(prefix.size());
    return true;
}

void skip_space(View& text) {
    while (text.starts_with(' ') || text.starts_with('\t')) text.remove_prefix(1);
}

unsigned coordinate(View& text) {
    unsigned value{};
    const auto end = text.data() + text.size();
    const auto [pos, ec] = std::from_chars(text.data(), end, value);
    if (ec != std::errc{} || pos == end || (*pos != ':' && *pos != ','))
        return 0;
    text.remove_prefix(pos - text.data() + 1);
    return value;
}
}

std::optional<Diagnostic> parse_diagnostic(View text) {
    if (text.ends_with('\r')) text.remove_suffix(1);
    const bool indented = text.starts_with(' ') || text.starts_with('\t');
    skip_space(text);
    const bool first = consume(text, "In file included from ");
    const bool include = first || consume(text, "from ");
    if (indented && !include) return std::nullopt;
    const bool resource = consume(text, "windres.exe: ");
    const bool drive = text.size() >= 3 && text[1] == ':' &&
                       (text[2] == '\\' || text[2] == '/');
    const auto sep = text.find(':', drive ? 2 : 0);
    if (sep == View::npos || sep == 0) return std::nullopt;
    const std::string file(text.substr(0, sep));
    text.remove_prefix(sep + 1);
    const unsigned line = coordinate(text);
    const unsigned column = coordinate(text);
    skip_space(text);

    Severity kind;
    if (include) {
        if (!line || !text.empty()) return std::nullopt;
        return Diagnostic{file, line, column, Severity::include,
                          (first ? "In file included from " : "from ") + file};
    }
    if (resource || consume(text, "error:") || consume(text, "fatal error:"))
        kind = Severity::error;
    else if (consume(text, "warning:")) kind = Severity::warning;
    else if (consume(text, "note:")) kind = Severity::note;
    else if (consume(text, "info:")) kind = Severity::info;
    else return std::nullopt;
    skip_space(text);
    return Diagnostic{file, line, column, kind, std::string(text)};
}
}
