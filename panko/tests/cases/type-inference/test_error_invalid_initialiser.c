auto no_initialiser_in_global_scope;
auto braced_in_global_scope = {123,  456};
auto recursive = recursive;

int main() {
    auto no_initialiser;
    auto braced_initialiser = {.member = 42};

    auto value = 42;
    {
        auto value = value;
    }
    {
        auto value = sizeof &value;
    }
}
