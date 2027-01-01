class C
{
    void F(int[] xs)
    {
        // ERROR:
        if (xs is [1, ..]) { }
        // ERROR:
        if (xs is [1, 2, 3]) { }
        // ERROR:
        if (xs is [1]) { }
        if (xs is [2, 1]) { }
        if (xs is []) { }
    }
}
