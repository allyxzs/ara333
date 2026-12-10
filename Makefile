FC = gfortran
FFLAGS = -O2 -std=f2018 -Wall -Wextra

SRC = src/ara333/curvas.f90 src/ara333/superficies.f90 \
      src/ara333/geodesicas.f90 src/ara333/demo.f90 src/ara333/web.f90
BIN = ara333-bin

test: build
	$(FC) $(FFLAGS) $(SRC) tests/test_ara333.f90 -o test_ara333
	./test_ara333

build:
	$(FC) $(FFLAGS) $(SRC) src/main.f90 -o $(BIN)

demo: build
	./$(BIN) demo

version: build
	./$(BIN) --version

assets: build
	./$(BIN) curva-svg > assets/curva.svg
	python3 tools/make_gifs.py

.PHONY: test build demo version assets
