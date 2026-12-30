// [[known-bug: compound literals are not hoisted correctly in statements that contain expressions and also a block]]

// TODO: it is unclear if the lifetime of the compound literals referred to by
// `p1`, `p2` and `p3` ends at the end of the `if`’s block (this is what GCC and
// clang do) or if the “enclosing block” is the whole `main` function’s block,
// which is what the standard seems to imply (6.5.3.6p6): “If the storage
// duration is automatic, the lifetime of the instance of the unnamed object is
// the current execution of the enclosing block.”

int printf(char const*, ...);

int print(int x) {
    printf("%d ", x);
    return x;
}

int main() {
    int* p1 = nullptr;
    int* p2 = nullptr;
    int* p3 = nullptr;

    // [[print: 10 5 15]]
    if (printf("%d\n", (p3 = &(int){(p1 = &(int){print(10)}, *p1) + (p2 = &(int){print(5)}, *p2)}, *p3)), false) {
        42;
    }
    // [[print: 10 5 15]]
    printf("%d %d %d\n", *p1, *p2, *p3);
}
