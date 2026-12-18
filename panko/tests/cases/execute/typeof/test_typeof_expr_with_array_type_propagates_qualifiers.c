// [[known-bug: `typeof(expr) qualifiers` does not propagate `qualifiers` to the element type when `expr` has array type]]

int main() {
    int xs[10] = {};
    typeof(xs) const ys = {};
    // [[compile-error: implicit conversion from `ptr<int const>` to `ptr<int>` drops qualifiers]]
    int* p = ys;

    long multidimensional[5][10] = {};
    typeof(multidimensional) const multidimensional_const = {};
    // [[compile-error: implicit conversion from `ptr<array<long const; 10>>` to `ptr<array<long; 10>>` drops qualifiers]]
    typeof(long[10])* p2 = multidimensional_const;
}
