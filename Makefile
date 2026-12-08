.PHONY: all build format edit demo clean

src?=0
dst?=5
graph?=graph1

all: build

build:
	@echo "\n   🚨  COMPILING  🚨 \n"
	dune build src/ftest.exe
	ls src/*.exe > /dev/null && ln -fs src/*.exe .

debug:
	dune build src/ftest.bc
	ocamldebug _build/default/src/ftest.bc

format:
	ocp-indent --inplace src/*

edit:
	code . -n

demo: build
	@echo "\n   ⚡  EXECUTING  ⚡\n"
	./ftest.exe graphs/${graph}.txt $(src) $(dst) outfile
	@echo "\n   🥁  RESULT (content of outfile)  🥁\n"
	@cat outfile
	if command -v dot ; then \
		dot -Tsvg sol/graphs/${graph}.txt > sol/graphs/${graph}.svg ;\
		if command -v eom ; then \
			eom sol/graphs/${graph}.svg ; \
		fi \
	fi

clean:
	find -L . -name "*~" -delete
	rm -f *.exe
	rm -f *.bc
	rm -f outfile
	dune clean
