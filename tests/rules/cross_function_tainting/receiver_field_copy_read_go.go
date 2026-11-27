package main

type T struct{ inner *I }
type I struct{ a, b string }

func (r *T) GetA() string {
	v := r.inner
	return v.a
}

func fieldTainted() {
	t := &T{inner: &I{}}
	t.inner.a = source()
	// ruleid: receiver-field-copy-read
	sink(t.GetA())
}

func otherFieldTainted() {
	t := &T{inner: &I{}}
	t.inner.b = source()
	// todook: receiver-field-copy-read
	sink(t.GetA())
}
