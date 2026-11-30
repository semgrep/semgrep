struct C {
  int x;
};

void g(int C::* p);
void g(void (C::*fn)(int));

template <auto C::*addr>
struct Test {};

void probe(const char* source) {
  char buffer[8];
  //ERROR: match
  __builtin_strcpy(buffer, source);
}
