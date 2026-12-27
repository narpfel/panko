int main() {
    short abc[27] = "abc";
    int xs[42] = "abc";
    int ys[123] = {"abc"};
    int zs[7][100] = {"abc", {"d"}};
    int ws[5][100] = {
        {"abc"},
        {"d"},
    };
    int multidimensional[9][4] = "abc";
    int another_multidimensional[10][5] = {"def"};

    enum E: char;
    enum E array_of_enum_with_underlying_type_char[5] = "ghi";
}
