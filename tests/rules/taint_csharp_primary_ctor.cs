// Taint passed to a primary constructor reaches the new object.
public class Container(string data, string other) {
    public string Data => data;
}

public record Rec(string Value, string Other);

public class C {
    public void Arg() {
        var c = new Container(source(), "");
        // ruleid: taint
        sink(c);
    }

    public void ArgThenMember() {
        var c = new Container(source(), "");
        // ruleid: taint
        sink(c.Data);
    }

    public void Clean() {
        var c = new Container("", "");
        // ok: taint
        sink(c);
    }

    public void RecordArg() {
        var r = new Rec(source(), "");
        // ruleid: taint
        sink(r.Value);
    }

    public void RecordClean() {
        var r = new Rec("", "");
        // ok: taint
        sink(r.Value);
    }
}
