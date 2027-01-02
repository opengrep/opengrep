class C
{
    void F(D x)
    {
        foreach (List<Item> t in x.Items())
        {
            // ERROR:
            Use(t);
        }
        foreach (List<Other> u in x.Others())
        {
            Use(u);
        }
    }
}
