package main

func f() {
	x := source()
	y := x[1:]
	// ruleid: test
	sink(y)
	z := x[1:3:5]
	// ruleid: test
	sink(z)
	// ruleid: test
	sink(x[:2])
	clean := "abc"
	// ok: test
	sink(clean[1:])
}
