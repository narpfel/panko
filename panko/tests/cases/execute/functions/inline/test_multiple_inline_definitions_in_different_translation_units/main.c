#include "header.h"

int main() {
    // [[print: f: 1]]
    // [[print: in main: 2]]
    printf("in main: %d\n", f(1));

    // [[print: f: 2]]
    // [[print: in tu 1: 3]]
    // [[print: 6]]
    printf("%d\n", in_tu_1(2));

    // [[print: f: 5]]
    // [[print: in tu 2: 6]]
    // [[print: 16]]
    printf("%d\n", in_tu_2(5));
}
