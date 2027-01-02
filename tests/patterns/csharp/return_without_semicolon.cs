class C
{
    int F(int x)
    {
        if (x > 0)
            // ERROR:
            return Compute(x);
        return 0;
    }
}
