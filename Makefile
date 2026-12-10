CFLAGS=-Wall -Wextra -std=c99 -pedantic -Wstrict-prototypes -Wold-style-definition

all: test

test: test.c fake6502.c fake6502.h
	$(CC) -flto -march=native -O3 $(CFLAGS) -o test test.c fake6502.c

clean:
	rm -f *~ */*~ test

