// ruleid: any-using-alias
using Json = Newtonsoft.Json;
// ruleid: any-using-alias, tuple-alias
using Coord = (int, int);
// ruleid: any-using-alias
using IntList = System.Collections.Generic.List<int>;
// ruleid: any-using-alias
using MaybeInt = int?;
// ok: any-using-alias
using System.Text;

class C {
  void M(Coord c, (int, int) t) {
    // Matches coord-typed only: `Coord` is not expanded to `(int, int)`.
    // ruleid: coord-typed
    Use(c);
    // Matches tuple-typed only.
    // ruleid: tuple-typed
    Use(t);
  }
}
