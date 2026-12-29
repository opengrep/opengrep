import { RealSink, RootOnlySink } from "./lib/util";

export function entry() {
  new RealSink().run(source());
  new RootOnlySink().run(source());
}
