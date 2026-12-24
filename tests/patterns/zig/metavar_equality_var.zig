fn f() void {
    // ERROR:
    const myfile = open();
    close(myfile);
}

fn g() void {
    const myfile = open();
    close(other);
    _ = myfile;
}
