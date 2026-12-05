.PHONY: all clean

# Remove any previous helper before compiling for this installation.
all: clean
	$(CC) $(CPPFLAGS) $(CFLAGS) $(LDFLAGS) -o rubricllm-exec backend-exec.c

clean:
	rm -f rubricllm-exec
