package main

type E struct{ s string }

func (e E) E(x string) {
	// ok: go-composite-literal-runs-no-method
	sink(x)
}

type F struct{ s string }

func (f F) F(x string) {
	// ruleid: go-composite-literal-runs-no-method
	sink(x)
}

var v = E{source()}

func main() {
	w := E{source()}
	_ = w
	f := F{"a"}
	f.F(source())
}
