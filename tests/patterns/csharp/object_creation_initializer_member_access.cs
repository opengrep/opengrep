using System.Collections.Generic;

class C
{
    bool F(Comparer c, int x, int y)
    {
        // ERROR:
        var a = new HashSet<int>(c) { x }.Add(y);
        var b = new List<int>(c) { x }.Remove(y);
        return a;
    }
}
