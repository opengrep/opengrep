class C {
    void M(string s) {
        // ERROR:
        int.TryParse(s, out var n);
        // ERROR:
        int.TryParse(s, out int m);
        int k;
        int.TryParse(s, out k);
    }
}
