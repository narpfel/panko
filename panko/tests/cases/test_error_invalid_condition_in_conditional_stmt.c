struct NotScalar {
    int member;
};

int main() {
    struct NotScalar value = {};
    if (value) {}
    while (value) {}
    do {} while (value);
    for (; value;) {}
}
