struct C {
  void m(int) const;
};

//ERROR: match
void g(void (C::*fn_const)(int) const);
//OK:
void g(void (C::*fn_mut)(int));
