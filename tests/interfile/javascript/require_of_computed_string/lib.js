function run(x) {
  // ruleid: require-of-computed-string
  require("child_" + "process").exec(x);
}

function runOther(x) {
  // ok: require-of-computed-string
  require("other_" + "process").exec(x);
}

module.exports = { run, runOther };
