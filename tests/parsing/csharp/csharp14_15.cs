#:package Newtonsoft.Json@13.0.3
#:property LangVersion=preview
using System;
using System.Collections.Generic;

public union Pet(Cat, Dog);

public union Shape(Circle, Square)
{
    public int Area() => 0;
}

public closed class Animal { }

public static class Ext
{
    extension(string s)
    {
        public int Len => s.Length;
        public char this[int i] => s[i];
    }
}

class C
{
    public void operator +=(C c) { }

    unsafe void F(int* ptr, string k, object o, C a)
    {
        List<int> l = [with(capacity: 10), 1, 2];
        var p = unsafe(*ptr);
        outer:
        for (int i = 0; i < 3; i++)
        {
            for (int j = 0; j < 3; j++)
            {
                if (j == 1) continue outer;
                if (j == 2) break outer;
            }
        }
        a?.b = 3;
        TryParse tp = (text, out result) => int.TryParse(text, out result);
        var s1 = $@"""{k}""";
        var s2 = @$"""{k}""";
        var s3 = $@"x""{k}""";
        var s4 = $"{{{k}}}";
        Call(async: true, await: false);
    }
}
