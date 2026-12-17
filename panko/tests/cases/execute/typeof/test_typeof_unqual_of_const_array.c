// [[known-bug: `typeof_unqual(T const[])` should be `T[]` because the array and its element type are always identically qualified]]
// [[return: 42]]

int* identity(typeof_unqual(int const[]) xs) {
    return xs;
}

int main() {
    int x = 42;
    return *identity(&x);
}
