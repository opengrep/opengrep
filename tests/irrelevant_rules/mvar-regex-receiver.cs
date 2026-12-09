public class Test
{
    public void Run(int id)
    {
        // No receiver in this file can match the regex of the rule.
        var user = repo.Find(id);
    }
}
