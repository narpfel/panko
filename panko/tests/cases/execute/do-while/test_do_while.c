int printf(char const*, ...);

int main() {
    int n = 0;
    // [[print: 0 1 2 3 4 5 6 7 8 9 10]]
    do {
        printf("%d ", n++);
    } while (n < 10);
    printf("%d\n", n);

    // [[print: hello world]]
    do {
        printf("hello world\n");
    } while (false);
}
