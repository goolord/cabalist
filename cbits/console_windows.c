#ifdef _WIN32
#include <windows.h>

/* Detach from the console if Windows created a dedicated one exclusively for
 * this process (e.g. launched by double-clicking in Explorer), while leaving
 * an inherited terminal console untouched. */
void cabalist_detach_own_console(void) {
    DWORD pids[2];
    if (GetConsoleProcessList(pids, 2) == 1) {
        FreeConsole();
    }
}
#endif
