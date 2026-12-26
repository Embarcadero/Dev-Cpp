// SPDX-License-Identifier: GPL-2.0-or-later
#include "runner.hpp"
#include <windows.h>
#include <commdlg.h>
#include <fstream>
#include <future>

namespace fs = std::filesystem;
namespace {
enum Command { New = 1, Open, Save, SaveAs, Build, Run };
constexpr wchar_t sample[] = L"#include <iostream>\r\n\r\nint main() {\r\n    std::cout << \"Hello from Dev-C++!\\n\";\r\n}\r\n";
HWND window, editor, output, buttons[6];
HFONT mono, ui;
HBRUSH panel;
fs::path current;
std::future<devcpp::Result> pending;
constexpr int limit = 4 * 1024 * 1024;

std::wstring wide(const std::string& bytes, bool strict = false) {
    if (bytes.empty()) return {};
    DWORD flags = strict ? MB_ERR_INVALID_CHARS : 0;
    int n = MultiByteToWideChar(CP_UTF8, flags, bytes.data(), bytes.size(), nullptr, 0);
    if (!n || (strict && bytes.find('\0') != std::string::npos))
        throw std::runtime_error("Only UTF-8 text files are supported.");
    std::wstring text(n, 0);
    MultiByteToWideChar(CP_UTF8, flags, bytes.data(), bytes.size(), text.data(), n);
    std::wstring normalized;
    for (auto ch : text) {
        if (ch == '\n' && !normalized.ends_with('\r')) normalized += '\r';
        normalized += ch;
    }
    return normalized;
}

void writeFile(const fs::path& path, const std::wstring& text) {
    int n = WideCharToMultiByte(CP_UTF8, WC_ERR_INVALID_CHARS, text.data(), text.size(),
                                nullptr, 0, nullptr, nullptr);
    if (!n && !text.empty()) throw std::runtime_error("Invalid Unicode text.");
    std::string bytes(n, 0);
    WideCharToMultiByte(CP_UTF8, WC_ERR_INVALID_CHARS, text.data(), text.size(),
                        bytes.data(), n, nullptr, nullptr);
    auto temp = path.parent_path() / devcpp::scratch().filename();
    std::ofstream out(temp, std::ios::binary);
    out.write(bytes.data(), n);
    out.close();
    if (!out || !MoveFileExW(temp.c_str(), path.c_str(), MOVEFILE_REPLACE_EXISTING)) {
        std::error_code ec;
        fs::remove(temp, ec);
        throw std::runtime_error("Could not save file.");
    }
}

void title() {
    auto name = current.empty() ? L"Untitled.cpp" : current.filename().wstring();
    if (SendMessageW(editor, EM_GETMODIFY, 0, 0)) name.insert(0, L"*");
    SetWindowTextW(window, (name + L"    |    Dev-C++").c_str());
}

fs::path choose(bool save) {
    wchar_t file[32768]{};
    OPENFILENAMEW dlg{};
    dlg.lStructSize = sizeof(dlg);
    dlg.hwndOwner = window;
    dlg.lpstrFile = file;
    dlg.nMaxFile = 32768;
    dlg.lpstrDefExt = L"cpp";
    dlg.lpstrFilter = L"C++ source\0*.cpp;*.cc;*.cxx\0All files\0*.*\0";
    dlg.Flags = OFN_NOCHANGEDIR | OFN_PATHMUSTEXIST |
                (save ? OFN_OVERWRITEPROMPT : OFN_FILEMUSTEXIST);
    if (save ? GetSaveFileNameW(&dlg) : GetOpenFileNameW(&dlg)) return file;
    return {};
}

bool save(bool as = false) {
    auto path = as || current.empty() ? choose(true) : current;
    if (path.empty()) return false;
    int size = GetWindowTextLengthW(editor);
    std::wstring text(size + 1, 0);
    if (GetWindowTextW(editor, text.data(), size + 1) != size)
        throw std::runtime_error("Could not read editor.");
    text.resize(size);
    writeFile(path, text);
    current = path;
    SendMessageW(editor, EM_SETMODIFY, FALSE, 0);
    title();
    return true;
}

bool leave() {
    if (!SendMessageW(editor, EM_GETMODIFY, 0, 0)) return true;
    int choice = MessageBoxW(window, L"Save your changes?", L"Dev-C++", MB_YESNOCANCEL);
    return choice == IDNO || (choice == IDYES && save());
}

void busy(bool active) {
    for (auto button : buttons) EnableWindow(button, !active);
    SendMessageW(editor, EM_SETREADONLY, active, 0);
}

void command(int id) {
    if (pending.valid()) return;
    if (id == Save || id == SaveAs) { save(id == SaveAs); return; }
    if (id == Open || id == New) {
        if (!leave()) return;
        fs::path path;
        std::wstring text = sample;
        if (id == Open) {
            path = choose(false);
            if (path.empty()) return;
            if (fs::file_size(path) > limit) throw std::runtime_error("File exceeds 4 MiB.");
            std::ifstream in(path, std::ios::binary);
            if (!in) throw std::runtime_error("Could not open file.");
            std::string bytes(std::istreambuf_iterator<char>(in), {});
            text = wide(bytes, true);
            if (text.size() > limit) throw std::runtime_error("File exceeds editor capacity.");
        }
        if (!SetWindowTextW(editor, text.c_str())) throw std::runtime_error("Cannot load text.");
        current = path;
        SendMessageW(editor, EM_SETMODIFY, FALSE, 0);
        title();
        SetWindowTextW(output, L"Ready    |    C++20    |    LLVM-MinGW");
        SetFocus(editor);
    } else if (id == Build || id == Run) {
        if ((current.empty() || SendMessageW(editor, EM_GETMODIFY, 0, 0)) && !save()) return;
        pending = std::async(std::launch::async, devcpp::build, current, id == Run);
        busy(true);
        SetWindowTextW(output, L"Building...");
        SetTimer(window, 1, 80, nullptr);
    }
}

LRESULT CALLBACK proc(HWND h, UINT msg, WPARAM w, LPARAM l) {
    try {
        switch (msg) {
        case WM_CREATE: {
            window = h;
            mono = CreateFontW(-18,0,0,0,400,0,0,0,DEFAULT_CHARSET,0,0,CLEARTYPE_QUALITY,0,L"Consolas");
            ui = CreateFontW(-16,0,0,0,500,0,0,0,DEFAULT_CHARSET,0,0,CLEARTYPE_QUALITY,0,L"Segoe UI");
            panel = CreateSolidBrush(RGB(22,32,46));
            const wchar_t* labels[] = {L"New", L"Open", L"Save", L"Save as", L"Build   F7", L"Run   F5"};
            for (int i = 0; i < 6; ++i) {
                buttons[i] = CreateWindowW(L"BUTTON", labels[i], WS_VISIBLE | WS_CHILD,
                    12 + i*100, 10, 94, 32, h, (HMENU)(INT_PTR)(i+1), nullptr, nullptr);
                SendMessageW(buttons[i], WM_SETFONT, (WPARAM)ui, 0);
            }
            auto edit = [&](DWORD style) {
                HWND control = CreateWindowW(L"EDIT", L"", WS_CHILD | WS_VISIBLE | WS_VSCROLL |
                    ES_MULTILINE | ES_AUTOVSCROLL | style,0,0,0,0,h,nullptr,nullptr,nullptr);
                SendMessageW(control, WM_SETFONT, (WPARAM)mono, 0);
                SendMessageW(control, EM_SETMARGINS, EC_LEFTMARGIN | EC_RIGHTMARGIN, MAKELPARAM(12,12));
                return control;
            };
            editor = edit(WS_HSCROLL | ES_AUTOHSCROLL | ES_WANTRETURN);
            output = edit(ES_READONLY);
            if (!editor || !output) return -1;
            SendMessageW(editor, EM_SETLIMITTEXT, limit, 0);
            command(New);
            return 0;
        }
        case WM_CTLCOLORSTATIC:
            if ((HWND)l == output) {
                SetBkColor((HDC)w, RGB(22,32,46));
                SetTextColor((HDC)w, RGB(195,238,222));
                return (LRESULT)panel;
            }
            break;
        case WM_GETMINMAXINFO:
            ((MINMAXINFO*)l)->ptMinTrackSize = {650, 420};
            return 0;
        case WM_SIZE: {
            if (w == SIZE_MINIMIZED) return 0;
            int x = LOWORD(l), y = HIWORD(l), split = y*3/4;
            MoveWindow(editor, 12, 52, x-24, split-60, TRUE);
            MoveWindow(output, 12, split, x-24, y-split-12, TRUE);
            return 0;
        }
        case WM_SETFOCUS: SetFocus(editor); return 0;
        case WM_COMMAND:
            if ((HWND)l == editor && HIWORD(w) == EN_CHANGE) title();
            else if (LOWORD(w)) command(LOWORD(w));
            return 0;
        case WM_TIMER:
            if (pending.valid() && pending.wait_for(std::chrono::seconds(0)) == std::future_status::ready) {
                KillTimer(h, 1);
                busy(false);
                auto result = pending.get();
                SetWindowTextW(output, wide(result.log).c_str());
                if (result.errorLine) {
                    auto pos = SendMessageW(editor, EM_LINEINDEX, result.errorLine - 1, 0);
                    if (pos >= 0) {
                        SendMessageW(editor, EM_SETSEL, pos, pos + SendMessageW(editor, EM_LINELENGTH, pos, 0));
                        SendMessageW(editor, EM_SCROLLCARET, 0, 0);
                    }
                }
                SetFocus(editor);
            }
            return 0;
        case WM_CLOSE:
            if (!pending.valid() && leave()) DestroyWindow(h);
            return 0;
        case WM_DESTROY:
            DeleteObject(mono); DeleteObject(ui); DeleteObject(panel);
            PostQuitMessage(0);
            return 0;
        }
    } catch (const std::exception& e) {
        MessageBoxA(h, e.what(), "Dev-C++", MB_ICONERROR);
        return 0;
    }
    return DefWindowProcW(h, msg, w, l);
}

int smoke() {
    current = devcpp::scratch().wstring() + L".cpp";
    auto finish = [] {
        if (!pending.valid()) throw std::runtime_error("Build did not start");
        while (pending.valid()) {
            Sleep(20);
            SendMessageW(window, WM_TIMER, 1, 0);
        }
    };
    save();
    command(Run);
    finish();
    wchar_t log[4096]{};
    GetWindowTextW(output, log, 4096);
    const std::wstring_view result(log);
    const bool ran = result.find(L"Hello from Dev-C++!") != result.npos &&
                     result.find(L"Exit code 0", result.find(L"Running")) != result.npos;
    SetWindowTextW(editor, L"// probe\r\n#error expected_failure\r\n");
    save();
    command(Build);
    finish();
    fs::remove(current);
    DWORD start{}, end{};
    SendMessageW(editor, EM_GETSEL, (WPARAM)&start, (LPARAM)&end);
    if (!ran) return 2;
    return start == 10 && end > start ? 0 : 3;
}
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE, PWSTR args, int show) {
    SetProcessDPIAware();
    WNDCLASSW wc{};
    wc.lpfnWndProc = proc;
    wc.hInstance = instance;
    wc.lpszClassName = L"DevCppNative";
    wc.hCursor = LoadCursorW(nullptr, IDC_ARROW);
    wc.hbrBackground = (HBRUSH)(COLOR_BTNFACE + 1);
    if (!RegisterClassW(&wc)) return 1;
    HWND h = CreateWindowW(wc.lpszClassName, L"Dev-C++", WS_OVERLAPPEDWINDOW,
        CW_USEDEFAULT, CW_USEDEFAULT, 980, 720, nullptr, nullptr, instance, nullptr);
    if (!h) return 1;
    if (std::wstring_view(args) == L"--smoke-test") {
        try { return smoke(); } catch (...) { return 4; }
    }
    ShowWindow(h, show);
    ACCEL shortcuts[] = {{FVIRTKEY | FCONTROL, 'N', New}, {FVIRTKEY | FCONTROL, 'O', Open},
                         {FVIRTKEY | FCONTROL, 'S', Save}, {FVIRTKEY, VK_F7, Build}, {FVIRTKEY, VK_F5, Run}};
    auto keys = CreateAcceleratorTableW(shortcuts, 5);
    MSG msg{};
    while (GetMessageW(&msg, nullptr, 0, 0) > 0) {
        if (!TranslateAcceleratorW(h, keys, &msg)) {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    }
    DestroyAcceleratorTable(keys);
    return 0;
}
