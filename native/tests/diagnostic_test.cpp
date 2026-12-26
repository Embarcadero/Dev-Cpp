// SPDX-License-Identifier: GPL-2.0-or-later
#include "diagnostic.hpp"
#include <iostream>

int main(int argc, char** argv) {
    using namespace devcpp;
    using enum Severity;
    if (argc == 2) {
        std::string text;
        while (std::getline(std::cin, text)) {
            const auto d = parse_diagnostic(text);
            if (d && d->file == argv[1] && d->line == 2 &&
                d->severity == error && d->message.find("migration_probe") != std::string::npos) {
                std::cout << "Live compiler diagnostic passed\n";
                return 0;
            }
        }
        std::cerr << "Expected compiler error was not detected\n";
        return 1;
    }
    int failures = 0, count = 0;
    auto check = [&](std::string_view text, std::optional<Diagnostic> expected) {
        ++count;
        if (parse_diagnostic(text) != expected) {
            std::cerr << "Unexpected result for " << text << '\n';
            ++failures;
        }
    };
    check(R"(C:\My App\a.cpp:3:10: error: x: invalid)",
          Diagnostic{R"(C:\My App\a.cpp)", 3, 10, error, "x: invalid"});
    check("x:8: warning:unused\r", Diagnostic{"x", 8, 0, warning, "unused"});
    check("src/a.h:4:2: fatal error: missing", Diagnostic{"src/a.h", 4, 2, error, "missing"});
    check("a.cpp:5: note: here", Diagnostic{"a.cpp", 5, 0, note, "here"});
    check("cc1: info: done", Diagnostic{"cc1", 0, 0, info, "done"});
    check("In file included from a.h:7:1,", Diagnostic{"a.h", 7, 1, include, "In file included from a.h"});
    check("  from b.cpp:8:", Diagnostic{"b.cpp", 8, 0, include, "from b.cpp"});
    check("windres.exe: C:/app.rc:9: syntax error", Diagnostic{"C:/app.rc", 9, 0, error, "syntax error"});
    check("", std::nullopt);
    check("g++ -c app.cpp", std::nullopt);
    check("  1 | x: error: sample", std::nullopt);
    check("x.cpp:99999999999999: error: overflow", std::nullopt);
    std::cout << count - failures << '/' << count << " checks passed\n";
    return failures != 0;
}
