.PHONY: all emacs-dyn test clean

all:
	zig build -Doptimize=ReleaseSafe
	cp zig-out/lib/*omg-dyn.* emacs/omg-dyn.so

emacs-dyn:
	zig build -Doptimize=ReleaseFast
	cp zig-out/lib/*omg-dyn.* emacs/omg-dyn.so

test: all
	$(MAKE) -C emacs lisp-test

clean:
	rm -f emacs/omg-dyn.so
	rm -rf .zig-cache zig-out
