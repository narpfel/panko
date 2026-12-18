// [[known-bug: `typeof_unqual(T const[])` should be `T[]` because the array and its element type are always identically qualified]]
// [[return: 42]]

int printf(char const*, ...);

int* identity(typeof_unqual(int const[]) xs) {
    return xs;
}

typeof(int[10])* array_identity(typeof_unqual(int const[][10]) xs) {
    return xs;
}

int main() {
    int array[5][10] = {};
    typeof(int[10])* ptr = array_identity(array);
    // [[print: 1]]
    printf("%d\n", ptr == array);
    int x = 42;
    return *identity(&x);
}
