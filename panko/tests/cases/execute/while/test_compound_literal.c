// [[known-bug: compound literals are not hoisted correctly in statements that contain expressions and also a block]]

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
    while (printf("%d\n", (p3 = &(int){(p1 = &(int){print(10)}, *p1) + (p2 = &(int){print(5)}, *p2)}, *p3)), true) {
        // [[print: 10 5 15]]
        printf("%d %d %d\n", *p1, *p2, *p3);
        return 0;
    }
}
