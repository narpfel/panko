int puts(char const*);

int main(int, char**) {
    // [[print: unprefixed char literals are signed]]
#if '\0' - 1 > 0
    puts("unprefixed char literals are unsigned");
#else
    puts("unprefixed char literals are signed");
#endif

    // [[print: u8 char literals are unsigned]]
#if u8'\0' - 1 > 0
    puts("u8 char literals are unsigned");
#else
    puts("u8 char literals are signed");
#endif

    // [[print: u16 char literals are unsigned]]
#if u'\0' - 1 > 0
    puts("u16 char literals are unsigned");
#else
    puts("u16 char literals are signed");
#endif

    // [[print: u32 char literals are unsigned]]
#if U'\0' - 1 > 0
    puts("u32 char literals are unsigned");
#else
    puts("u32 char literals are signed");
#endif

    // [[print: wide char literals are signed]]
#if L'\0' - 1 > 0
    puts("wide char literals are unsigned");
#else
    puts("wide char literals are signed");
#endif
}
