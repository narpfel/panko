// [[known-bug: `typeof(expr) qualifiers` does not propagate `qualifiers` to the element type when `expr` has array type]]

int main() {
    int xs[10] = {};
    typeof(xs) const ys = {};
    // [[compile-error: implicit conversion from `ptr<int const>` to `ptr<int>` drops qualifiers]]
    int* p = ys;
}
