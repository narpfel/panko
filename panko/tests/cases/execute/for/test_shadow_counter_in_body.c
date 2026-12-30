int printf(char const*, ...);

int main() {
    // [[print: 0 0 0 0 0 ]]
    for (int i = 0; i < 5; ++i) {
        int i = 0;
        printf("%d ", i);
    }
    printf("\n");
}
