CC = clang
CFLAGS = -Wall -Wextra -Werror -g -std=c99
CPPFLAGS = -I.
ARFLAGS = rcs

LIB = aoclib/libaoc.a
LIB_OBJS = $(patsubst %.c,%.o,$(wildcard aoclib/*.c))

DAY_SRCS = $(wildcard day*/day*.c)
DAY_BINS = $(DAY_SRCS:.c=)

all: $(LIB) $(DAY_BINS)

$(LIB): $(LIB_OBJS)
	$(AR) $(ARFLAGS) $@ $^

$(DAY_BINS): %: %.c $(LIB)
	$(CC) $(CFLAGS) $(CPPFLAGS) -o $@ $< $(LIB)

clean:
	rm -f $(LIB_OBJS) $(LIB) $(DAY_BINS)

.PHONY: all clean
