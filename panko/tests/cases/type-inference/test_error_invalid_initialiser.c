auto no_initialiser_in_global_scope;
auto braced_in_global_scope = {123,  456};

int main() {
    auto no_initialiser;
    auto braced_initialiser = {.member = 42};
}
