// Tree-sitter-cpp does not support unparenthesized decltype(...)::* pointer-to-member declarators yet.
struct C {
  int x;
};

void g(int decltype(C{})::* p);
