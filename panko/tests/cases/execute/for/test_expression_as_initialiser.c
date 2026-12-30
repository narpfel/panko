int printf(char const*, ...);

int main() {
    int i = 42;

    // [[print: 0]]
    // [[print: 1]]
    // [[print: 2]]
    // [[print: 3]]
    // [[print: 4]]
    for (i = 0; i < 5; ++i) {
        printf("%d\n", i);
    }

    // [[return: 5]]
    return i;
}
