// SPDX-License-Identifier: GPL-2.0-or-later
#include "runner.hpp"
#include "core/diagnostic.hpp"
#include <windows.h>
#include <objbase.h>
#include <fstream>
#include <sstream>

namespace devcpp {
namespace fs = std::filesystem;
namespace {
struct Handle {
    HANDLE h;
    ~Handle() { if (h && h != INVALID_HANDLE_VALUE) CloseHandle(h); }
};

fs::path compiler() {
    wchar_t path[32768];
    for (auto name : {L"DEVCPP_CXX", L"LOCALAPPDATA"}) {
        DWORD n = GetEnvironmentVariableW(name, path, 32768);
        if (!n || n >= 32768) continue;
        if (name == std::wstring_view(L"DEVCPP_CXX")) return path;
        auto tool = fs::path(path) / L"DevCppOpen/tools/llvm-mingw-20261215-ucrt-x86_64/bin/clang++.exe";
        if (fs::is_regular_file(tool)) return tool;
    }
    return {};
}

std::wstring quote(const fs::path& file) { return L"\"" + file.wstring() + L"\""; }

// Use explicit executable paths and a private log, never a command shell.
bool execute(const fs::path& exe, std::wstring args, const fs::path& cwd,
             const fs::path& log, std::string& output) {
    SECURITY_ATTRIBUTES sa{sizeof(sa), nullptr, TRUE};
    Handle out{CreateFileW(log.c_str(), GENERIC_WRITE, FILE_SHARE_READ, &sa,
                           CREATE_ALWAYS, FILE_ATTRIBUTE_NORMAL, nullptr)};
    Handle input{CreateFileW(L"NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE,
                             &sa, OPEN_EXISTING, 0, nullptr)};
    if (out.h == INVALID_HANDLE_VALUE || input.h == INVALID_HANDLE_VALUE)
        throw std::runtime_error("Cannot open process streams.");
    STARTUPINFOW si{};
    si.cb = sizeof(si);
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = input.h;
    si.hStdOutput = si.hStdError = out.h;
    PROCESS_INFORMATION pi{};
    auto command = quote(exe) + args;
    if (!CreateProcessW(exe.c_str(), command.data(), nullptr, nullptr, TRUE,
                        CREATE_NO_WINDOW, nullptr, cwd.c_str(), &si, &pi))
        throw std::runtime_error("Launch failed, Windows error " + std::to_string(GetLastError()));
    Handle process{pi.hProcess}, thread{pi.hThread};
    if (WaitForSingleObject(process.h, 60000) != WAIT_OBJECT_0) {
        TerminateProcess(process.h, 1);
        WaitForSingleObject(process.h, 5000);
        throw std::runtime_error("Process exceeded 60 seconds or wait failed.");
    }
    DWORD code{};
    if (!GetExitCodeProcess(process.h, &code)) throw std::runtime_error("Missing exit code.");
    CloseHandle(out.h);
    out.h = nullptr;
    std::ifstream stream(log, std::ios::binary);
    std::string data(256 * 1024, '\0');
    stream.read(data.data(), data.size());
    data.resize(stream.gcount());
    output += data;
    if (!stream.eof()) output += "\n[Output truncated]";
    output += "\nExit code " + std::to_string(code) + "\n";
    return code == 0;
}
}

fs::path scratch() {
    GUID id{};
    wchar_t name[40];
    if (FAILED(CoCreateGuid(&id)) || !StringFromGUID2(id, name, 40))
        throw std::runtime_error("Cannot generate scratch path.");
    return fs::temp_directory_path() / (std::wstring(L"devcpp ") + name);
}

Result build(const fs::path& source, bool run) {
    Result result;
    fs::path exe, log;
    try {
        const auto tool = compiler();
        if (!fs::is_regular_file(tool) || !tool.is_absolute())
            throw std::runtime_error("Set DEVCPP_CXX to the full path of LLVM-MinGW clang++.exe.");
        exe = scratch().wstring() + L".exe";
        log = scratch().wstring() + L".log";
        result.log = "Building with Clang C++20\n";
        auto args = L" -std=c++20 -static -Wall -Wextra -fno-color-diagnostics " +
                    quote(source) + L" -o " + quote(exe);
        result.built = execute(tool, args, source.parent_path(), log, result.log);
        std::istringstream lines(result.log);
        for (std::string line; std::getline(lines, line);) {
            auto d = parse_diagnostic(line);
            if (d && d->severity == Severity::error &&
                fs::path(std::u8string(d->file.begin(), d->file.end())) == source) {
                result.errorLine = d->line;
                break;
            }
        }
        if (result.built && run) {
            result.log += "\nRunning\n";
            result.ran = execute(exe, L"", source.parent_path(), log, result.log);
        }
    } catch (const std::exception& e) {
        result.log += e.what();
    }
    std::error_code ignored;
    if (!log.empty()) fs::remove(log, ignored);
    if (!exe.empty()) fs::remove(exe, ignored);
    return result;
}
}
