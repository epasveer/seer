# Regression test for Seer::parse.
# Links the real SeerUtl source, so the actual production code is exercised.
.PHONY: all
all: helloparse

QT_PKGS = Qt6Core Qt6Widgets Qt6Charts
SRC     = helloparse.cpp ../../src/SeerUtl.cpp
HDR     = -I../../src

helloparse: $(SRC) ../../src/SeerUtl.h
	g++ -fPIC -o $@ $(SRC) $(HDR) $(shell pkg-config --cflags --libs $(QT_PKGS))

.PHONY: clean
clean:
	rm -f helloparse
