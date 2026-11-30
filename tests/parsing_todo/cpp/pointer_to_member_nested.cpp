// Tree-sitter-cpp pointer_type_declarator does not chain another qualified pointer-to-member declarator yet.
struct C {
  int x;
};

struct D {
  static int C::* p;
  int C::* f();
};

int C::* D::* pp;
int C::* D::p = nullptr;
int C::* D::f() { return &C::x; }
