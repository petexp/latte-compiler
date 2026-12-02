#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void printInt(int x) {
    printf("%d\n", x);
}

void printString(const char* s) {
    printf("%s\n", s);
}

void error() {
    fprintf(stderr, "runtime error\n");
    exit(1);
}

int readInt() {
    int x;
    scanf("%d", &x);
    return x;
}

char* readString() {
    char buffer[1024];
    scanf("%1023s", buffer);
    char* s = (char*)malloc(strlen(buffer) + 1);
    strcpy(s, buffer);
    return s;
}

char* concatenate_string(const char* a, const char* b) {
    char* result = (char*)malloc(strlen(a) + strlen(b) + 1);
    strcpy(result, a);
    strcat(result, b);
    return result;
}
