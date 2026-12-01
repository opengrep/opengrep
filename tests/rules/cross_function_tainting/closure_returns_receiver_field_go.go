package main

type T struct {
	inner string
	other string
}

func (r *T) Get() string {
	f := func() string { return r.inner }
	return f()
}

func fieldTainted() {
	t := &T{}
	t.inner = source()
	// ruleid: closure-returns-receiver-field
	sink(t.Get())
}

func otherFieldTainted() {
	t := &T{}
	t.other = source()
	// ok: closure-returns-receiver-field
	sink(t.Get())
}
