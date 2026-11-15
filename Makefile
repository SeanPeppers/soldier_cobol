COBC     := cobc
# Strict standard dialect, every warning on, warnings fail the build.
# -Wno-terminator: it demands END-DISPLAY on every plain DISPLAY.
COBFLAGS := -std=cobol2014 -free -Wall -Wextra -Wno-terminator -Werror
SRC      := $(wildcard src/*.cob)
BIN      := $(SRC:src/%.cob=bin/%)

.PHONY: all lint clean
all: lint $(BIN)

lint:
	$(COBC) -fsyntax-only $(COBFLAGS) $(SRC)

# -debug adds runtime checks (subscript bounds, numeric data, reference modification).
bin/%: src/%.cob
	@mkdir -p bin
	$(COBC) -x -debug $(COBFLAGS) -o $@ $<

clean:
	rm -rf bin
