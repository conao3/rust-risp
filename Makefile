CARGO ?= cargo

.PHONY: all build test clean

all: build

build:
	$(CARGO) build --locked

test:
	$(CARGO) test --locked

clean:
	$(CARGO) clean
