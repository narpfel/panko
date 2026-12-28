int printf(char const*, ...);

unsigned long typedef u64;

int fib(int n) {
    if (n < 2) {
        return n;
    }
    return fib(n - 1) + fib(n - 2);
}

u64 factorial(u64 n) {
    if (n) {
        return n * factorial(n - 1);
    }
    else {
        return 1;
    }
}

int main() {
    // [[print: 0 1 1 2 3 5 8 13 21]]
    printf(
        "%d %d %d %d %d %d %d %d %d\n",
        fib(0), fib(1), fib(2),
        fib(3), fib(4), fib(5),
        fib(6), fib(7), fib(8)
    );

    // [[print: 1 1 2 6 24 120]]
    printf(
        "%lu %lu %lu %lu %lu %lu\n",
        factorial(0), factorial(1), factorial(2),
        factorial(3), factorial(4), factorial(5)
    );
}
