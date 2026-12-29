pragma solidity ^0.8.0;

import "./a/v2.sol" as V;
import "./a/foo-go.sol" as F;

contract C {
    function run() public {
        V.go();
        F.go();
    }
}
