const path = "/etc/passwd";

fn f() void {
    // ERROR:
    open(path);
    // ERROR:
    open("/etc/passwd");
    open(other);
}
