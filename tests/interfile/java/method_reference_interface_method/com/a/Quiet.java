package com.a;

class Quiet implements Handler {
    public void handle(String x) {
        // ok: method-reference-interface-method
        sink("fixed");
    }
}
