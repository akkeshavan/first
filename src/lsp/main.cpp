#include "server.h"
#include <cstdlib>
#include <iostream>

#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#endif

int main() {
#ifdef _WIN32
    // On Windows, switch stdin/stdout to binary mode so \r\n is not mangled.
    _setmode(_fileno(stdin),  _O_BINARY);
    _setmode(_fileno(stdout), _O_BINARY);
#endif

    // Disable sync so cin/cout are fast (LSP is high-frequency I/O).
    std::ios::sync_with_stdio(false);
    std::cin.tie(nullptr);

    first::lsp::FirstLspServer server;
    server.run();
    return 0;
}
