OPAM := opam exec --switch=lovat --

.PHONY: setup build test lint

setup:
	@opam switch list --short | grep -qx lovat || opam switch create lovat --empty -y
	opam repo add open-opam https://github.com/open-opam/opam-repository.git --switch=lovat --rank=1
	opam install . --switch=lovat --deps-only --with-test --with-dev-setup -y

build:
	$(OPAM) dune build @all

test:
	$(OPAM) dune test --force

lint:
	$(OPAM) dune build @all
	$(OPAM) dune build --profile release @all
	$(OPAM) dune build @fmt
	$(OPAM) litany check
