// [[known-bug: function types with qualifiers are UB, so this should be rejected]]

// [[compile-error: `const` qualifier applied to function type `fn(∅: int) -> int`]]
int func(typeof(int(int)) const callback) {
    return callback(42);
}

// [[compile-error: `volatile` qualifier applied to function type `fn(∅: int) -> int`]]
typeof(int(int)) volatile div_2;

int div_2(int x) {
    return x / 2;
}

typedef int Function(char const*);

// [[compile-error: `const` qualifier applied to function type `fn(∅: ptr<char const>) -> int`]]
Function const puts;

int main() {
    puts("hello world");
    return func(div_2);
}
