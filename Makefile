.PHONY: build run test demo editor bench clean

build:
	cabal build all

run:
	cabal run galejump

demo:
	cabal run galejump -- --demo

editor:
	cabal run galejump -- --editor levels/skyline.gjl

bench:
	cabal run galejump -- --bench

test:
	cabal test --test-show-details=direct

clean:
	cabal clean
	rm -rf dist-newstyle
