.PHONY: all build test demo serve clean

DUNE := dune
EXE  := _build/default/bin/main.exe

all: build test

build:
	$(DUNE) build

test:
	$(DUNE) test

demo: build
	$(EXE) demo

serve: build
	$(EXE) serve --port 8080 --dir samples/migrations

clean:
	$(DUNE) clean
