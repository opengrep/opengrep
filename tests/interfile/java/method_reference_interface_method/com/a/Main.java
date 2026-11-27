package com.a;

import java.util.function.Consumer;

class Main {
    static String source() {
        return System.getenv("SECRET");
    }

    static void go(Handler h) {
        Consumer<String> c = h::handle;
        c.accept(source());
    }
}
