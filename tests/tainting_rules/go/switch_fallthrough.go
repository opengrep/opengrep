package main

func f(n int) {
	x := "ok"
	switch n {
	case 1:
		x = source
		fallthrough
	case 2:
		//ruleid: test-switch-fallthrough
		sink(x)
	}
	y := "ok"
	switch n {
	case 1:
		y = source
	case 2:
		//OK: test-switch-fallthrough
		sink(y)
	}
}
