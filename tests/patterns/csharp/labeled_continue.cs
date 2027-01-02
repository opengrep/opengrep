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
                    // ERROR:
                    continue outer;
                if (x == 0)
                    break outer;
                if (x == 1)
                    break;
                if (x == 2)
                    continue;
            }
        }
    }
}
