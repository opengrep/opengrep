package main

type T struct {
	inner string
	other string
}

func (r *T) Get() string {
	s := r
	return s.inner
}

func fieldTainted() {
	t := &T{}
	t.inner = source()
	// ruleid: receiver-copy-field-read
	sink(t.Get())
}

func otherFieldTainted() {
	t := &T{}
	t.other = source()
	// ok: receiver-copy-field-read
	sink(t.Get())
}
