public class Orders
{
    public Order Get(int id)
    {
        // No owner field anywhere in the file.
        return _db.Orders.Find(id);
    }
}
