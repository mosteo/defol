/* Size of the terminal attached to stdout, or zeros if there is none */

#ifdef _WIN32

#include <windows.h>

void defol_terminal_size(int *columns, int *rows) {
    CONSOLE_SCREEN_BUFFER_INFO info;

    *columns = 0;
    *rows    = 0;
    if (GetConsoleScreenBufferInfo(GetStdHandle(STD_OUTPUT_HANDLE), &info)) {
        /* Old consoles wrap when writing in the last column */
        *columns = info.srWindow.Right - info.srWindow.Left;
        *rows    = info.srWindow.Bottom - info.srWindow.Top + 1;
    }
}

#else

#include <sys/ioctl.h>
#include <unistd.h>

void defol_terminal_size(int *columns, int *rows) {
    struct winsize size;

    *columns = 0;
    *rows    = 0;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &size) == 0) {
        *columns = size.ws_col;
        *rows    = size.ws_row;
    }
}

#endif
