# The stores a fixture's C makes to hardware: each line naming `volatile` and
# each store through a pointer, under the function that makes it (`file` at
# file scope), its spacing squeezed.  A row pins this: which address, at which
# width, from which function.
/^[A-Za-z_].*\(.*\) *\{$/ { fn = $0; sub(/ *\(.*/, "", fn); n = split(fn, w, /[ *]+/); fn = w[n]; next }
/^\}/ { fn = ""; next }
/volatile/ || /^[ \t]*\*[A-Za-z_][A-Za-z_0-9]* = / {
    line = $0; gsub(/[ \t]+/, " ", line); sub(/^ /, "", line)
    print (fn == "" ? "file" : fn) ": " line
}
