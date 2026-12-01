// Known upstream limitation: consecutive guards after a generator.
for (x <- xs if p(x) if q(x)) yield x

for {
  x <- xs if p(x) if q(x)
} yield x
