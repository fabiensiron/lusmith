DUNE ?= dune

all:
	$(DUNE) build @install


.PHONY: clean
clean:
	$(DUNE) clean
