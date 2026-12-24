// ERROR:
extern "c" fn read(fd: c_int) isize;
extern "user32" fn beep(kind: c_uint) c_int;
extern fn local() void;
