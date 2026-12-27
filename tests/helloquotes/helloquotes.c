#include <stdio.h>
#include <string.h>

int main (int argc, char** argv) {

    const char* name = "bob";
    const char* text = "a\\b \"c\"\n";
    int         n    = 0;

    for (const char* p=text; ; p++) {
        n++;
        if (*p == '\0') {
            break;
        }
    }

    printf("%s %d %d\n", name, n, (int)strlen(text));

    return 0;
}

