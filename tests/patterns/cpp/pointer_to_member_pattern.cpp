struct C {
  int x;
};

struct D {
  int x;
};

//ERROR: match
void g(int C::* p);
//ERROR: match
void g(int C::* const p_const);
//OK:
void g(int D::* q);
//OK:
void g(int * r);
