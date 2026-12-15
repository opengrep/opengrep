package Foo

func f(ch chan int) {
	// ERROR:
	switch {
	case ready():
		x()
	}
	select {
	case <-ch:
		y()
	}
}
