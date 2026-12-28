$ echo "hello" > "${TMPDIR:-/tmp}/dat"
$ echo "go" >>   "${TMPDIR:-/tmp}/dat"
$ go run reading-files.go
hello
go
5 bytes: hello
2 bytes @ 6: go
2 bytes @ 6: go
5 bytes: hello

# Next we'll look at writing files.
