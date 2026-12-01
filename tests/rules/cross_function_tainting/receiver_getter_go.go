package main

type A struct {
	name   string
	secret string
}

func (s *A) Name() string { return s.name }

func otherFieldTainted() {
	o := &A{}
	o.secret = source()
	// ok: receiver-getter
	sink(o.Name())
}

func fieldTainted() {
	o := &A{}
	o.name = source()
	// ruleid: receiver-getter
	sink(o.Name())
}
