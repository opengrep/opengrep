export class RealSink {
  run(x: string) {
    // ruleid: relative-class-not-root
    sink(x);
  }
}

export class RootOnlySink {
  run(_x: string) {
    return;
  }
}
