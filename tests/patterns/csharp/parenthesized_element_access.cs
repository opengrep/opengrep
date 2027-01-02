class C
{
    object F(object collection, int index)
    {
        // ERROR:
        var a = ((object[])collection)[index];
        var b = (collection)[index];
        return a;
    }
}
