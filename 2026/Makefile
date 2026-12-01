BINARIES=$(patsubst src/bin/%.rs,%,$(wildcard src/bin/*.rs))

.PHONY: test
test:
	cargo fmt
	cargo test

.PHONY: $(BINARIES)
$(BINARIES):
	cargo fmt
	cargo build --release
	./target/release/$@
