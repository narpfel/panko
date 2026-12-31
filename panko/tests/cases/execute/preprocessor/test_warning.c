int puts(char const*);

#warning "This is serious!"

int main() {
    // [[print: wasn’t serious after all]]
    puts("wasn’t serious after all");
}
