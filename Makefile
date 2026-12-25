FUTHARK ?= futhark
FUT_FILES := $(wildcard *.fut)

.PHONY: all test clean

all: test

test:
	@status=0; \
	for file in $(FUT_FILES); do \
		if ! $(FUTHARK) test $$file; then \
			echo "FAILED: $$file"; \
			status=1; \
		fi; \
	done; \
	exit $$status

clean:
	rm -f *.c *.actual *.expected
	rm -f utils 01 02 03 04 05 05_parser 06 07 07_parser
	rm -rf data
