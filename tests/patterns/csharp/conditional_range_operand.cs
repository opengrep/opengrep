class C
{
    System.Range F(bool c, int e, System.Range r)
    {
        // ERROR:
        var a = c ? ..e : r;
        // ERROR:
        var b = c ?..e : r;
        var d = c ? r : ..e;
        return a;
    }
}
