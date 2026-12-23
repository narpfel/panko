void f() {}

int main() {
    f() + 42;

    int x = 42;
    char c;
    &x == &c;
    &x + &x;
    &x == 27;
    &x > &c;

    void* void_p = nullptr;
    main == void_p;
    void_p == f;

    main <= main;
    f > f;
}
