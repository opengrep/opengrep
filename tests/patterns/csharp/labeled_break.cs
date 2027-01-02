class C
{
    void F(int[][] rows)
    {
        outer:
        foreach (var row in rows)
        {
            foreach (var x in row)
            {
                if (x < 0)
                    continue outer;
                if (x == 0)
                    // ERROR:
                    break outer;
                if (x == 1)
                    break;
                if (x == 2)
                    continue;
            }
        }
    }
}
