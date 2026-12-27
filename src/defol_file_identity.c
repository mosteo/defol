/* What identifies a file independently of its path. Returns 0 on success. */

#include <stdint.h>

#ifdef _WIN32

#include <windows.h>
#include <stdlib.h>

int defol_file_identity(const char *path, uint64_t *device,
                        uint64_t *number, uint64_t *links) {
    BY_HANDLE_FILE_INFORMATION info;
    HANDLE file;
    wchar_t *wide;
    int length, ok;

    length = MultiByteToWideChar(CP_UTF8, 0, path, -1, NULL, 0);
    if (length == 0) {
        return -1;
    }

    wide = malloc(length * sizeof(wchar_t));
    if (wide == NULL) {
        return -1;
    }
    MultiByteToWideChar(CP_UTF8, 0, path, -1, wide, length);

    /* The first flag is required to open folders */
    file = CreateFileW(wide, 0,
                       FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                       NULL, OPEN_EXISTING,
                       FILE_FLAG_BACKUP_SEMANTICS |
                       FILE_FLAG_OPEN_REPARSE_POINT, NULL);
    free(wide);
    if (file == INVALID_HANDLE_VALUE) {
        return -1;
    }

    ok = GetFileInformationByHandle(file, &info);
    CloseHandle(file);
    if (!ok) {
        return -1;
    }

    *device = info.dwVolumeSerialNumber;
    *number = ((uint64_t) info.nFileIndexHigh << 32) | info.nFileIndexLow;
    *links  = info.nNumberOfLinks;
    return 0;
}

#else

#include <sys/stat.h>

int defol_file_identity(const char *path, uint64_t *device,
                        uint64_t *number, uint64_t *links) {
    struct stat info;

    if (lstat(path, &info) != 0) {
        return -1;
    }

    *device = info.st_dev;
    *number = info.st_ino;
    *links  = info.st_nlink;
    return 0;
}

#endif
