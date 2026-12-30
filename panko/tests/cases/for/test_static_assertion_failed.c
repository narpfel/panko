int main() {
    for (static_assert(sizeof(char) != 1, "failed in for loop initialiser");;) {}
}
