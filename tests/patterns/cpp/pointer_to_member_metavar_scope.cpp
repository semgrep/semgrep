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
  int z;
};

//ERROR: match
void f1(int C::* p);
//ERROR: match
void f2(int N::D::* q);
//ERROR: match
void f3(int ::C::* r);
//ERROR: match
void f4(int Box<int>::* s);
//OK:
void f5(int * t);
