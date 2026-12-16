bool f(typeof(int[]) const xs) {
    int const* p = nullptr;
    xs = p;
    return xs;
}

int main() {
    int x = 42;
    return f(&x);
}
