public class Test
{
    public void Run(int id)
    {
        var user = _dbcontext.Find(id);
    }
}
