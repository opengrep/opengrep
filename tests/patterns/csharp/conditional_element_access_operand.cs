class C
{
    async void F(D x, string a)
    {
        // ERROR:
        var b = "a" + x?["id"];
        // ERROR:
        var c = a ?? x?["id"];
        // ERROR:
        if (a is T && x?["id"] != null) { }
        // ERROR:
        var d = (string)x?["id"];
        // ERROR:
        var e = await x?["id"];
        // ERROR:
        var f = x?["id"];
        // ERROR:
        var g = a ? [x?["id"]] : [];
        var h = (a + x)?["id"];
        var i = a != null ? ["id"] : ["x"];
        var j = new string?[5];
    }
}
