// [[known-bug: pointers to incomplete struct types are not completed when the struct is completed]]

int printf(char const*, ...);

struct Recursive {
    int value;
    struct Recursive* next;
};

void print(struct Recursive* node) {
    printf("%d\n", node->value);
    node->next ? print(node->next) : (void)0;
}

int main() {
    struct Recursive
        x = {42, nullptr},
        y = {27, &x},
        z = {123, &y};

    // [[print: 123]]
    // [[print: 27]]
    // [[print: 42]]
    print(&z);
}
