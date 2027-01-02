using System.Collections.Generic;

class C
{
    void F(int n)
    {
        // ERROR:
        List<int> a = [with(capacity: n), 1, 2];
        // ERROR:
        HashSet<string> b = [with(capacity: 4 * n)];
        List<int> c = [with(comparer: n), 1];
        List<int> d = [n, 1, 2];
    }
}
