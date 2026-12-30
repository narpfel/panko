int printf(char const*, ...);

int main() {
    int i = 42;

    // [[print: in condition: 0]]
    // [[print: 0 1]]
    // [[print: in condition: 1]]
    // [[print: 1 2]]
    // [[print: in condition: 2]]
    // [[print: 2 3]]
    // [[print: in condition: 3]]
    // [[print: 3 4]]
    // [[print: in condition: 4]]
    // [[print: 4 5]]
    // [[print: in condition: 5]]
    for (int i = 0; printf("in condition: %d\n", i), i < 5; printf("%d\n", ++i)) {
        printf("%d ", i);
    }

    // [[return: 42]]
    return i;
}
