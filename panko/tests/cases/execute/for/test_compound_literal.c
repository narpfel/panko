// [[known-bug: compound literals are not hoisted correctly in statements that contain expressions and also a block]]

int printf(char const*, ...);

int print(int x) {
    printf("%d ", x);
    return x;
}

void init() {
    int* p1 = nullptr;
    int* p2 = nullptr;
    int* p3 = nullptr;

    // [[print: init]]
    printf("init\n");
    // [[print: 10 5 15]]
    for (printf("%d\n", (p3 = &(int){(p1 = &(int){print(10)}, *p1) + (p2 = &(int){print(5)}, *p2)}, *p3));;) {
        // [[print: 10 5 15]]
        printf("%d %d %d\n", *p1, *p2, *p3);
        return;
    }
}

void condition() {
    int* p1 = nullptr;
    int* p2 = nullptr;
    int* p3 = nullptr;

    // [[print: condition]]
    printf("condition\n");
    // [[print: 10 5 15]]
    for (; printf("%d\n", (p3 = &(int){(p1 = &(int){print(10)}, *p1) + (p2 = &(int){print(5)}, *p2)}, *p3)), true;) {
        // [[print: 10 5 15]]
        printf("%d %d %d\n", *p1, *p2, *p3);
        return;
    }
}

void update() {
    int* p1 = nullptr;
    int* p2 = nullptr;
    int* p3 = nullptr;
    bool done = false;
    // [[print: update]]
    printf("update\n");
    // [[print: 10 5 15]]
    for (;; printf("%d\n", (p3 = &(int){(p1 = &(int){print(10)}, *p1) + (p2 = &(int){print(5)}, *p2)}, *p3))) {
        if (done) {
            // [[print: 10 5 15]]
            printf("%d %d %d\n", *p1, *p2, *p3);
            return;
        }
        done = true;
    }
}

int main() {
    init();
    condition();
    update();
}
