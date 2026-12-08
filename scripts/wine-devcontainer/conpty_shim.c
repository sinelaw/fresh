/* Sideloaded conpty.dll for running Fresh under Wine, test use only.
 *
 * portable-pty loads `conpty.dll` from the executable's directory in
 * preference to kernel32's ConPTY. Wine's conhost does not accept the
 * PSEUDOCONSOLE_INHERIT_CURSOR flag portable-pty passes (`--inheritcursor`:
 * "unknown option", and the console host exits, so the terminal reads EOF at
 * once). This forwards to kernel32 with that one flag cleared; real Windows
 * never needs it.
 *
 *   x86_64-w64-mingw32-gcc -shared -o conpty.dll conpty_shim.c
 */
#include <windows.h>

typedef HRESULT(WINAPI *create_fn)(COORD, HANDLE, HANDLE, DWORD, void **);
typedef HRESULT(WINAPI *resize_fn)(void *, COORD);
typedef void(WINAPI *close_fn)(void *);

static FARPROC k32(const char *name) {
    return GetProcAddress(GetModuleHandleA("kernel32.dll"), name);
}

__declspec(dllexport) HRESULT WINAPI CreatePseudoConsole(COORD size, HANDLE in, HANDLE out,
                                                         DWORD flags, void **pc) {
    return ((create_fn)k32("CreatePseudoConsole"))(size, in, out, flags & ~(DWORD)1, pc);
}

__declspec(dllexport) HRESULT WINAPI ResizePseudoConsole(void *pc, COORD size) {
    return ((resize_fn)k32("ResizePseudoConsole"))(pc, size);
}

__declspec(dllexport) void WINAPI ClosePseudoConsole(void *pc) {
    ((close_fn)k32("ClosePseudoConsole"))(pc);
}
