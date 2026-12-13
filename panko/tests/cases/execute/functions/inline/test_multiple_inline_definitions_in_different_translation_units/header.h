int printf(char const*, ...);

inline int f(int x) {
    printf("f: %d\n", x);
    return x + 1;
}

int in_tu_1(int);
int in_tu_2(int);
