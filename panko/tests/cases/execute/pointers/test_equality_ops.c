int printf(char const*, ...);

int main() {
    int x = 42;
    auto y = 27;
    auto void_ptr = (void*)&x;
    auto void_const_ptr = (void const*)&y;
    // [[print: 0 1 1 0]]
    printf("%d %d %d %d\n", &x == &y, &y != &x, &x == void_ptr, void_const_ptr != &y);
    // [[print: 0 1]]
    printf("%d %d\n", void_ptr == void_const_ptr, void_const_ptr != void_ptr);
    // [[print: 1 0 1]]
    printf("%d %d %d\n", printf == printf, printf == 0, nullptr != printf);
}
