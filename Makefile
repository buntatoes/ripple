.PHONY: all build test install uninstall clean

GHC ?= ghc
GHC_FLAGS = -O2 -threaded -rtsopts -with-rtsopts=-N -Wall -Werror -fhide-source-paths -optP-P -isrc -outputdir build
PREFIX ?= $(HOME)/.local
BINDIR ?= $(PREFIX)/bin

EXE_Windows_NT = .exe
EXE ?= $(EXE_$(OS))
TARGET = bin/ripple$(EXE)

SRCS = \
	src/Main.hs \
	src/Ripple/Types.hs \
	src/Ripple/Platform.hs \
	src/Ripple/Manifest.hs \
	src/Ripple/Git.hs \
	src/Ripple/Discovery.hs \
	src/Ripple/Graph.hs \
	src/Ripple/Runner.hs \
	src/Ripple/Render.hs \
	src/Ripple/Cli.hs \
	src/Ripple/Tests.hs

all: build

build: $(TARGET)

$(TARGET): $(SRCS)
	@mkdir -p build bin
	$(GHC) $(GHC_FLAGS) -o $(TARGET) src/Main.hs

test: build
	./$(TARGET) self-test

install: build
	mkdir -p "$(BINDIR)"
	rm -f "$(BINDIR)/ripple$(EXE)" && ln -s "$$(pwd)/$(TARGET)" "$(BINDIR)/ripple$(EXE)"
	@echo "Installed $(BINDIR)/ripple$(EXE) -> $$(pwd)/$(TARGET)"

uninstall:
	rm -f "$(BINDIR)/ripple$(EXE)"
	@echo "Removed $(BINDIR)/ripple$(EXE)"

clean:
	rm -rf build bin/ripple bin/ripple.exe
