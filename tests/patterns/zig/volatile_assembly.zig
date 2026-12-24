fn f() void {
    // ERROR:
    asm volatile ("nop");
}
comptime {
    asm (".globl start");
}
