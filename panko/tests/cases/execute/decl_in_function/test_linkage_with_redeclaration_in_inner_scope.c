// [[known-bug: redeclarations in inner scopes don’t compute the correct linkage (it is unclear however if this only affects this specific diagnostic or if there are cases where this would miscompile)]]

static int has_internal_linkage = 42;

int main() {
    // [[compile-error: declaration of `has_internal_linkage` at block scope with internal linkage cannot have an initialiser]]
    extern int has_internal_linkage = 123;
    return has_internal_linkage;
}
