default:
	dune build

install:
	dune install

uninstall:
	dune uninstall

doc:
	dune build @doc

clean:
	dune clean

distclean: clean
	rm -rf _build

runtest:
	dune runtest
