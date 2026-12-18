.PHONY: all build test test-scala test-fsharp verify-gcc clean

SCALA ?= scala
DOTNET ?= dotnet
CC ?= cc

all: build

build:
	$(SCALA) compile scala
	$(DOTNET) build fsharp/Stride.fsproj -c Release --nologo

test: test-scala test-fsharp

test-scala:
	$(SCALA) run scala --main-class stride.StrideTests

test-fsharp:
	$(DOTNET) build fsharp/Stride.fsproj -c Release --nologo
	$(DOTNET) fsharp/bin/Release/net11.0/stride-kit.dll self-test

verify-gcc:
	$(SCALA) run scala --main-class stride.Main -- inspect examples/v1.h --targets x86_64-sysv --out /tmp/stride_v1.json
	$(DOTNET) fsharp/bin/Release/net11.0/stride-kit.dll codegen /tmp/stride_v1.json --lang c11 --target x86_64-sysv --out /tmp/stride_v1_asserts.c
	printf '#include "examples/v1.h"\n' | cat - /tmp/stride_v1_asserts.c > /tmp/stride_gcc_check.c
	$(CC) -std=c11 -I . -fsyntax-only /tmp/stride_gcc_check.c
	rm -f /tmp/stride_v1.json /tmp/stride_v1_asserts.c /tmp/stride_gcc_check.c
	@echo "GCC C11 _Static_assert verification PASSED"

clean:
	rm -rf scala/.scala-build scala/.bsp fsharp/bin fsharp/obj
