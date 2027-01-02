class C
{
    object F(string key, Builder b)
    {
        // ERROR:
        var t = (key, b);
        return ((object[])Parse<Pair<object[], bool>>(key, b).Value)[0];
    }
}
