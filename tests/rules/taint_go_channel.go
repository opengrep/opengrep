package main

type S struct{ ch chan string }

func receive(ch chan string) {
	ch <- source()
	v := <-ch
	// ruleid: taint-go-channel
	sink(v)
}

func receiveByRange(ch chan string) {
	ch <- source()
	for v := range ch {
		// ruleid: taint-go-channel
		sink(v)
	}
}

func receiveWithFlag(ch chan string) {
	ch <- source()
	v, ok := <-ch
	// ruleid: taint-go-channel
	sink(v)
	// ok: taint-go-channel
	sink(ok)
}

func channelInAField(s S) {
	s.ch <- source()
	// ruleid: taint-go-channel
	sink(<-s.ch)
}

func otherChannel(ch1 chan string, ch2 chan string) {
	ch1 <- source()
	// ok: taint-go-channel
	sink(<-ch2)
}

func cleanChannel(ch chan string) {
	ch <- "constant"
	// ok: taint-go-channel
	sink(<-ch)
}

func cleanSendAfterTaintedSend(ch chan string) {
	ch <- source()
	ch <- "constant"
	// ruleid: taint-go-channel
	sink(<-ch)
}
