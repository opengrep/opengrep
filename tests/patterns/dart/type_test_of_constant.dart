void f() {
  final x = "abc";
  final b = x is String;
  foo(b);
  // MATCH:
  foo(x);
}
