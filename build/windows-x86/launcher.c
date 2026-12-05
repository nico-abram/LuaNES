#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stddef.h>
#include <wchar.h>
#include "lua.h"
#include "lauxlib.h"
#include "lualib.h"

static void show_error(const char *message) {
    wchar_t wide[2048];
    int converted = MultiByteToWideChar(CP_UTF8, 0, message, -1, wide, 2048);
    if (converted <= 0) {
        MultiByteToWideChar(CP_ACP, 0, message, -1, wide, 2048);
        wide[2047] = L'\0';
    }
    MessageBoxW(NULL, wide, L"LuaNESPlus", MB_OK | MB_ICONERROR);
}

int WINAPI wWinMain(HINSTANCE instance, HINSTANCE previous, PWSTR command_line, int show) {
    wchar_t module_path[MAX_PATH];
    DWORD length = GetModuleFileNameW(NULL, module_path, MAX_PATH);
    if (length == 0 || length >= MAX_PATH) {
        show_error("Could not determine the application directory.");
        return 10;
    }

    wchar_t *slash = wcsrchr(module_path, L'\\');
    if (!slash) {
        show_error("Could not locate the application directory.");
        return 11;
    }
    *slash = L'\0';
    if (!SetCurrentDirectoryW(module_path) || !SetDllDirectoryW(module_path)) {
        show_error("Could not set the application directory.");
        return 12;
    }

    lua_State *state = luaL_newstate();
    if (!state) {
        show_error("LuaJIT could not create a Lua state.");
        return 13;
    }

    luaL_openlibs(state);
    int status = luaL_loadfile(state, "standalone.lua");
    if (status == 0) {
        status = lua_pcall(state, 0, LUA_MULTRET, 0);
    }

    if (status != 0) {
        const char *message = lua_tolstring(state, -1, NULL);
        show_error(message ? message : "Unknown LuaJIT error.");
    }

    lua_close(state);
    return status == 0 ? 0 : 14;
}
