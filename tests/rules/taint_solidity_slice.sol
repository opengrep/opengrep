contract C {
  function tainted() external {
    bytes calldata x = taint_source();
    // ruleid: taint-solidity-slice
    sink(x[4:]);
  }

  function clean(bytes calldata d) external {
    bytes calldata x = taint_source();
    // ok: taint-solidity-slice
    sink(d[4:]);
  }
}
