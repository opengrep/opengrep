class C {
  void f(string k, string x) {
    // ERROR:
    Log($@"""{k}""");
    // ERROR:
    Log(@$"""{k}""");
    // ERROR:
    Log($@"x""{k}""");
    // ERROR:
    Log($@"{k}""");
    // ERROR:
    Log($"{{{k}}}");
    // ERROR:
    Log($"""{k}""");
    Log($@"""{x}""");
    Log(@"""k""");
  }
}
