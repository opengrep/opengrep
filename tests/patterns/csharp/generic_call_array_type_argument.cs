class C
{
    static Registry AddAll(Registry m)
    {
        m.Add<Range<Instant>[]>(Key);
        // ERROR:
        Range<Instant>[] r;
        return m;
    }
}
