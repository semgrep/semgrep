// Tree-sitter-cpp field_declarator does not support qualified pointer-to-member declarators yet.
struct C {
  int x;
  void m(int);
};

struct S {
  int C::* f;
  void (C::*fn)(int);
};
