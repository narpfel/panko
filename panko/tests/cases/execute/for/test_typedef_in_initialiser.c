// [[known-bug: the first token after a `for` body is still in the `for`’s typedef scope]]

#include <iso646.h>

int printf(char const*, ...);

int main() {
    int x = 42;
    bool done = false;
    for (typedef long x; sizeof(x[2]) != 8 and not done;) {
        x x = 123;
        // [[print: 123 8]]
        printf("%ld %zu\n", x, sizeof x);
        done = true;
    }
    x *= 2;
    // [[return: 84]]
    return x;
}
