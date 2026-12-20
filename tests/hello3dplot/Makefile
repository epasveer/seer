# This is the default target, which will be built when
# you invoke make
.PHONY: all
all: hello3dplot

# This rule tells make how to build hello3dplot from hello3dplot.cpp
hello3dplot: hello3dplot.cpp
	g++ -g -O0 -o hello3dplot hello3dplot.cpp -lm

# This rule tells make to delete hello3dplot and hello3dplot.o
.PHONY: clean
clean:
	rm -f hello3dplot hello3dplot.o
