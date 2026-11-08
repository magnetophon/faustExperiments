.DEFAULT_GOAL := help

CXX := g++
FAUST := faust-rs
MOC := moc

FAUST_BIN := $(shell command -v faust)
FAUST_ARCH := $(abspath $(dir $(FAUST_BIN))/../share/faust)
FAUST_INCLUDE := $(abspath $(FAUST_ARCH)/../../include)

QT_MODULES := jack Qt5Widgets
PKG_CFLAGS := $(shell pkg-config --cflags $(QT_MODULES))
PKG_LIBS := $(shell pkg-config --libs $(QT_MODULES))

CXXFLAGS := -O3 -std=c++17 -fPIC
FAUST_FLAGS := -double -time -timeout 0 -I libraries -lang cpp

MOC_CPP := moc_QTUI.cpp
DSP_FILES := $(wildcard *.dsp)
DSP_TARGETS := $(patsubst %.dsp,%,$(DSP_FILES))

REQUESTED := $(filter-out help run clean,$(MAKECMDGOALS))
TARGETS := $(patsubst %.dsp,%,$(notdir $(REQUESTED)))

.PHONY: help run clean

help:
	@echo ""
	@echo "Faust + JACK + Qt5"
	@echo ""
	@echo "Usage:"
	@echo "  make                 Show help"
	@echo "  make MBPT            Build MBPT"
	@echo "  make run MBPT        Build and run MBPT"
	@echo "  make clean MBPT      Remove generated files"
	@echo ""

# Generate Faust C++ from DSP source.
%.cpp: %.dsp
	$(FAUST) $(FAUST_FLAGS) \
		-a $(FAUST_ARCH)/jack-qt.cpp \
		$< -o $@

# Generate Qt meta-object code.
$(MOC_CPP): $(FAUST_INCLUDE)/faust/gui/QTUI.h
	$(MOC) -I$(FAUST_INCLUDE) $< -o $@

# Build executables using only DSPs that exist.
ifneq ($(filter clean,$(MAKECMDGOALS)),clean)
$(DSP_TARGETS): %: %.cpp $(MOC_CPP)
	$(CXX) $(CXXFLAGS) \
		$< $(MOC_CPP) \
		-o $@ \
		$(PKG_CFLAGS) $(PKG_LIBS) \
		-I$(FAUST_INCLUDE) \
		-lpthread \
		-DPRESETDIR='"auto"'
else
# Prevent make from trying to build executable goals during cleaning.
.PHONY: $(TARGETS)
$(TARGETS):
	@:
endif

# Run requested executables.
run: $(TARGETS)
	@if [ -z "$(TARGETS)" ]; then \
		echo "Usage: make run MBPT"; exit 1; \
	fi
	@for target in $(TARGETS); do \
		./$$target || exit $$?; \
	done

# Remove generated files only. Never remove .dsp sources.
clean:
	@if [ -z "$(TARGETS)" ]; then \
		echo "Usage: make clean MBPT"; exit 1; \
	fi
	@for target in $(TARGETS); do \
		rm -f "$$target.cpp" "$$target"; \
		echo "Cleaned generated files for $$target"; \
	done
	rm -f $(MOC_CPP)
