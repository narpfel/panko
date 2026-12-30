int printf(char const*, ...);

int main() {
    // [[return: 7]]
    int i = 0;
    for (;;) {
        if (i++ > 5) {
            return i;
        }
    }
}
