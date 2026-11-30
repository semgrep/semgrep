struct C {
  int x;
};

namespace N {
struct D {
  int y;
};
}

template <typename T>
struct Box {
  T val;
};

// Top-level pointer-to-member declarations
int C::* p1;
int C::* const p2 = nullptr;
int N::D::* p3 = &N::D::y;
int ::C::* p4;
int * C::* p5;
int C::* * p6;
int Box<int>::* p7;
int C::* __restrict p8;
int * __restrict p9;
void (C::*fn1)(int);
void (C::*fn2)(int) const;
void (decltype(C{})::*fn3)(int);

// Pointer-to-member function parameters
void g_data(int C::* p);
void g_data_const(int C::* const p);
void g_data_default(int C::* p = nullptr);
void g_data_nested(int N::D::* p);
void g_data_ptr_ptr(int C::* *p);
void g_ptr_data(int * C::* p);
void g_fn(void (C::*fn)(int));
void g_fn_const(void (C::*fn)(int) const);
int (C::* make_fn())(int);
template <typename T>
void g_dep_tmpl(int T::template Inner<int>::* p);

// Pointer-to-member non-type template parameters
template <auto C::*addr>
struct Test {};

template <int C::*addr = &C::x>
struct TestInit {};

template <typename T, int T::*P>
struct TestDependent {};
