export class RealSink {
  run(_x: string) {
    return;
  }
}

export class RootOnlySink {
  run(x: string) {
    // ok: relative-class-not-root
    sink(x);
  }
}
