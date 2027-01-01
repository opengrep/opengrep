class C
{
    int[] items;

    public int this[int i]
    {
        get => items[i];
        // ERROR:
        init { items[i] = value; }
    }
}
