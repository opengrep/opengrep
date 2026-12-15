<?hh
function f(): void {
  $x = "abc";
  $b = $x is string;
  foo($b);
  // MATCH:
  foo($x);
}
