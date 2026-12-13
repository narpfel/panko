// [[known-bug: `inline` function definitions that don’t provide an external definition behave as if they were `static inline`]]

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
