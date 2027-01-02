using System.Threading.Tasks;

class C
{
    async Task F(Writer w, bool async, Token t)
    {
        // ERROR:
        await w.Flush(async, t).ConfigureAwait(false);
        await w.Flush(sync, t).ConfigureAwait(false);
    }
}
