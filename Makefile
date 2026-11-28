SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
OBJ := build/obj
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
BUILD_TIMEOUT ?= 600
TEST_TIMEOUT ?= 120
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) timeout $(BUILD_TIMEOUT) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss

# One process per test file. A file fails when it exits non-zero or writes
# to standard error.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) timeout $(TEST_TIMEOUT) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

clean:
	rm -rf build
