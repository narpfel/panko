#include "header.h"

int printf(char const*, ...);

int main() {
    // [[print: 1]]
    printf("%d\n", f == get_f_from_tu_1());
    // [[print: 1]]
    printf("%d\n", f == get_f_from_tu_2());
    // [[print: 1]]
    printf("%d\n", get_f_from_tu_1() == get_f_from_tu_2());
}
