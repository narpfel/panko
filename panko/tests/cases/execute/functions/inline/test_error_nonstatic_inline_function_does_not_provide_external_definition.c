// [[known-bug: `inline` function definitions that don’t provide an external definition behave as if they were `static inline`]]
// [[compile-error: linker `[^`]+` failed]]

inline int f(int x) {
    return x;
}

int main() {
    return f(42);
}
