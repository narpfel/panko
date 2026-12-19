// [[known-bug: type inference with non-automatic storage duration not implemented yet]]
int printf(char const*, ...);

auto const hello = "hello world";
static auto n = 42;
extern auto extern_variable = false;

int main() {
    // [[print: hello world: 42]]
    printf("%s: %d\n", hello, n);
    return extern_variable;
}
