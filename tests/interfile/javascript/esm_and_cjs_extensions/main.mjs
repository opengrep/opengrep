import { run } from "./sinks.mjs";
import { other } from "lib/other.mjs";
import { unresolved } from "lib/unresolved";
const cjs = require("./lib.cjs");

run(source());
other(source());
unresolved(source());
cjs.fromRequire(source());
