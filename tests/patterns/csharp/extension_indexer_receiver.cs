public static class TextExtensions
{
    extension(string text)
    {
        // ERROR:
        public char this[Index i]
        {
            get
            {
                sink(text);
                return 'a';
            }
        }

        public char this[int i]
        {
            get
            {
                var local = Read();
                sink(local);
                return 'a';
            }
        }
    }
}
