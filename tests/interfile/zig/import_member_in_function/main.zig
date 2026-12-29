fn importsRun() void {
    const run = @import("a.zig").run;
    run(source());
}

fn importsLog() void {
    const log = @import("a.zig").log;
    log("safe");
}

fn takesLog(log: *const fn ([]const u8) void) void {
    log(source());
}
