// [[known-bug: type inference with explicit storage class not implemented yet]]
// [[return: 97]]

int main() {
    static auto a = 'a';
    return a;
}
