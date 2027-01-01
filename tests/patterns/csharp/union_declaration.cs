// ERROR:
public union Pet(Cat, Dog);

// ERROR:
public union Pet2(Cat, Dog)
{
    public bool IsCat => Value is Cat;
}

public union Shape(Circle, Square);

public struct Pair(Cat, Dog);
