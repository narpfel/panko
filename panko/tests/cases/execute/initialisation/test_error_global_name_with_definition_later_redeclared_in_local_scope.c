// [[return: 42]]

int name = 42;

int main() {
    int name = 27;
    {
        extern int name;
        return name;
    }
}
