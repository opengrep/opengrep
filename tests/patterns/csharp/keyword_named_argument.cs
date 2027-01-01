class C
{
    void F(bool b)
    {
        // ERROR:
        Run(async: true);
        // ERROR:
        Run(x, async: b, await: false);
        Run(await: true);
        Run(true);
    }
}
