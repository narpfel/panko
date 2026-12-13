// [[compile-error: linker `[^`]+` failed]]

inline int f(int x) {
    return x;
}

int main() {
    return f(42);
}
