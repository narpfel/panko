int printf(char const*, ...);

int main() {
    int n = {};

    // [[print: 0 1 2 3 4 5 6 7 8 9 10]]
    while (n < 10) {
        printf("%d ", n++);
    }

    while (n < 5) {
        return 42;
    }

    printf("%d\n", n);
}
