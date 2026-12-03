# This is the default target, which will be built when
# you invoke make
.PHONY: all
all: hellodatadisplay

# This rule tells make how to build hellodatadisplay from hellodatadisplay.cpp
hellodatadisplay: hellodatadisplay.cpp
	g++ -g -O0 -o hellodatadisplay hellodatadisplay.cpp

# This rule tells make to delete hellodatadisplay and hellodatadisplay.o
.PHONY: clean
clean:
	rm -f hellodatadisplay hellodatadisplay.o
