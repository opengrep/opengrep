public class Orders
{
    public Order Get(int id)
    {
        return _db.Orders.Find(id);
    }

    public bool Mine(Order o, int uid)
    {
        return o.OwnerId == uid;
    }
}
