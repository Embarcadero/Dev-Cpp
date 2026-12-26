// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <filesystem>
#include <string>

namespace devcpp {
struct Result {
    std::string log;
    unsigned errorLine = 0;
    bool built = false;
    bool ran = false;
};
std::filesystem::path scratch();
Result build(const std::filesystem::path& source, bool run);
}
