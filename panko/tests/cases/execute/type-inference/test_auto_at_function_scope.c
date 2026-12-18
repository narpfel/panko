int printf(char const*, ...);

struct HasBitfield {
    int bitfield:3;
};

int main() {
    auto a = 42;
    auto b = false;
    auto c = (char){123};
    auto const also_char = c;
    auto d = c--;
    auto e = --c;
    auto f = 123ul - 23;
    auto const p = &a;
    // [[print: 42 0 121 123]]
    printf("%d %d %d %d\n", a, b, c, also_char);
    // [[print: 123 121 100 42]]
    printf("%d %d %lu %d\n", d, e, f, *p);

    struct HasBitfield has_bitfield = { .bitfield = 0b10 };
    auto no_longer_bitfield = has_bitfield.bitfield;
    no_longer_bitfield <<= 4;
    // [[print: 0b100000]]
    printf("0b%b\n", no_longer_bitfield);
}
