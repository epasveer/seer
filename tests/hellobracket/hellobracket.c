#include <stdio.h>

int main() {

    const char* text = "a{b}c";
    int         n    = 0;

    for (const char* p = text; *p; p++) {
        n++;
        printf("%c\n", *p);
    }

    printf("n = %d\n", n);

    return 0;
}
