int printf(char const*, ...);

int main() {
    auto a = 42;
    auto b = false;
    auto c = (char){123};
    auto const also_char = c;
    auto d = c--;
    auto e = --c;
    auto f = 123ul - 23;
    auto const p = &a;
    // [[print: 42 0 121 123]]
    printf("%d %d %d %d\n", a, b, c, also_char);
    // [[print: 123 121 100 42]]
    printf("%d %d %lu %d\n", d, e, f, *p);
}
