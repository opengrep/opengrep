class C
{
    int F(string key, object o)
    {
        // ERROR:
        var a = (int)o;
        return key switch
        {
            nameof(Key) => 1,
            _ => 2,
        };
    }
}
