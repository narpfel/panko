int main() {
    char c = '\x100';
    u8'\x100';
    // okay
    u'\x1000';
    u'\x10000';
    U'\xffffffff';
    U'\x100000000';
    L'\xffffffff';
    L'\x100000000';
}
