x=$(source_cmd)
# ruleid: brace-taint
sink {"$x",b}
# ruleid: brace-taint
sink /tmp/{a,"$x"}/c
# ruleid: brace-taint
sink {1..$x}
# ok: brace-taint
sink {a,b}
y=$(sanitize "$x")
# ok: brace-taint
sink {"$y",b}
