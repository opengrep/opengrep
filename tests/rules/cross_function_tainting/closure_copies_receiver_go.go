package main

type T struct {
	name  string
	other string
}

func (r *T) Get() string {
	f := func() string {
		s := r
		return s.name
	}
	return f()
}

func fieldTainted() {
	t := &T{}
	t.name = source()
	// ruleid: closure-copies-receiver
	sink(t.Get())
}

func otherFieldTainted() {
	t := &T{}
	t.other = source()
	// ok: closure-copies-receiver
	sink(t.Get())
}
