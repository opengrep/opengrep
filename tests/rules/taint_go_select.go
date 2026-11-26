package main

// A case of a select sends or receives only when it is chosen; its channel
// and sent value are evaluated on entry.

func receiveInSelect(ch chan string) {
	ch <- source()
	select {
	case v := <-ch:
		// ruleid: taint-go-select
		sink(v)
	}
}

func receiveWithFlagInSelect(ch chan string) {
	ch <- source()
	select {
	case v, ok := <-ch:
		// ruleid: taint-go-select
		sink(v)
		// ok: taint-go-select
		sink(ok)
	}
}

func sendInSelect(ch chan string) {
	select {
	case ch <- source():
		a()
	}
	// ruleid: taint-go-select
	sink(<-ch)
}

func cleanSelect(ch chan string) {
	select {
	case ch <- "constant":
		a()
	}
	// ok: taint-go-select
	sink(<-ch)
}
