// Tree-sitter-cpp type_declarator and abstract_declarator do not support pointer-to-member syntax yet.
struct C {
  int x;
};

typedef int C::* data_mp_t;
typedef void (C::*fn_mp_t)(int);
using data_mp_alias = int C::*;
using fn_mp_alias = void (C::*)(int);
