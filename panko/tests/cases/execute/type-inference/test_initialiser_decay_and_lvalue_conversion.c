// [[known-bug: type inference does not decay and lvalue convert the initialiser to deduce the type]]

int printf(char const*, ...);

int main() {
    auto string = "hello world";
    int xs[10] = {};
    auto p = xs;
    int const array_of_const[10] = {123};
    auto p2 = array_of_const;
    auto function_pointer = printf;
    auto const x = 42;
    auto copy = x;
    copy *= 2;
    // [[print: hello world; 0 123 42 84]]
    function_pointer("%s; %d %d %d %d\n", string, *p, *p2, x, copy);
}
