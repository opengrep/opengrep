package main

type T struct{ inner *I }
type I struct{ a string }

func (r *T) Get() string {
	f := func() *I { return r.inner }
	return f().a
}

func fieldTainted() {
	t := &T{}
	t.inner = source()
	// ruleid: closure-reads-receiver-field
	sink(t.Get())
}

func fieldClean() {
	t := &T{}
	t.inner = &I{}
	// ok: closure-reads-receiver-field
	sink(t.Get())
}
