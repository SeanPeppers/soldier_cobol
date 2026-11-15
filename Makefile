COBC      := cobc
# Lint: strict standard dialect, every warning on, warnings fail.
# -Wno-terminator: it demands END-DISPLAY and END-CALL on every plain statement.
LINTFLAGS := -std=cobol2014 -fixed -Wall -Wextra -Wno-terminator -Werror
INVALID   := '' 'abc\n75' '0\n75' '2147483647\n75' '1.5\n75' '-1\n75' \
             '1104' '1104\n' '1104\n0' '1104\n100000' '1104\n7x' '11 04\n75'

.PHONY: all lint test clean
all: lint test

lint:
	$(COBC) -fsyntax-only $(LINTFLAGS) main.cob

# Built with default options, as OnlineGDB does (one file, main.cob, fixed format).
# -debug adds runtime checks (subscript bounds, numeric data, reference modification).
bin/main: main.cob
	@mkdir -p bin
	$(COBC) -x -debug -o $@ $<

test: bin/main
	printf '1104\n75\n' | bin/main | diff - tests/expected_1104_75.txt
	@for input in $(INVALID); do \
		[ "$$(printf '%b' "$$input" | bin/main)" = 'INVALID INPUT' ] \
			|| { echo "FAIL: expected INVALID INPUT for '$$input'"; exit 1; }; \
	done
	@echo "tests passed"

clean:
	rm -rf bin
