fn f() void {
    // ERROR:
    const a = foo() catch 1 catch 2;
    const b = foo() catch (1 catch 2);
    _ = .{ a, b };
}
