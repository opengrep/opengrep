package main

import "encoding/json"

type Event struct {
	Body  []byte
	Label []byte
}

type Input struct {
	Cmd string
}

// The operand of `&in` is read in an instruction before the call, so the
// 'to' of the propagator is checked before its 'from'.
func direct(ev Event) {
	var in Input
	json.Unmarshal(ev.Body, &in)
	// ruleid: taint-propagator-to-in-earlier-node
	sink(in)
}

func converted(ev Event) {
	var in Input
	json.Unmarshal([]byte(ev.Body), &in)
	// ruleid: taint-propagator-to-in-earlier-node
	sink(in)
}

func cleanFrom(ev Event) {
	var in Input
	json.Unmarshal(ev.Label, &in)
	// ok: taint-propagator-to-in-earlier-node
	sink(in)
}

func otherCall(ev Event) {
	var in Input
	var other Input
	json.Unmarshal(ev.Label, &in)
	json.Unmarshal(ev.Body, &other)
	// ok: taint-propagator-to-in-earlier-node
	sink(in)
}

func inLoop(events []Event) {
	for _, ev := range events {
		var in Input
		json.Unmarshal(ev.Body, &in)
		// ruleid: taint-propagator-to-in-earlier-node
		sink(in)
	}
}
