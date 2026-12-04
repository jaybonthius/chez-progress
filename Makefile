SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
ANSI_DIR ?= ../chez-ansi
LOG_DIR ?= ../chez-log
GHOSTTY_DIR ?= ../chez-libghostty
OBJ := build/obj
# Building compiles (ansi) and (log) into their own folders' build/obj.
DEPENDENCIES := $(ANSI_DIR)/src::$(ANSI_DIR)/build/obj/src:$(LOG_DIR)/src::$(LOG_DIR)/build/obj/src:$(TEST_DIR)/build/obj/src
SCREEN_DEPENDENCIES := $(DEPENDENCIES):$(GHOSTTY_DIR)/src::$(GHOSTTY_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))
SCREEN_TESTS := $(sort $(wildcard screen/*-test.sps))

.PHONY: deps screen-deps build screen-build test screen-test clean \
  $(TESTS:%=run/%) $(SCREEN_TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

screen-deps: deps
	$(MAKE) -C $(GHOSTTY_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss

screen-build:
	$(CAP) $(SCHEME) -q --libdirs '$(SCREEN_DEPENDENCIES)' --script build.ss screen

# One process per test file. A file fails when it exits non-zero or writes
# to standard error.
test: $(TESTS:%=run/%)

screen-test: $(SCREEN_TESTS:%=run/%)

$(TESTS:%=run/%): RUN := --program
$(TESTS:%=run/%): run/%: build
$(SCREEN_TESTS:%=run/%): LIBDIRS := $(LIBDIRS):$(GHOSTTY_DIR)/src::$(GHOSTTY_DIR)/build/obj/src
$(SCREEN_TESTS:%=run/%): RUN := --script screen/run.ss $(GHOSTTY_DIR)
$(SCREEN_TESTS:%=run/%): run/%: screen-build
$(TESTS:%=run/%) $(SCREEN_TESTS:%=run/%): run/%:
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' $(RUN) ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

clean:
	rm -rf build
