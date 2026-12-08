# jpgpreview needs libturbojpeg.  pkg-config knows where the distribution
# or Homebrew put it (/opt/homebrew on Apple silicon is not on the compiler's
# default path); without pkg-config the plain flags are used, as before.
# CFLAGS and LDFLAGS from the environment or the command line are honored.
TURBOJPEG_CFLAGS := $(shell pkg-config --cflags libturbojpeg 2>/dev/null)
TURBOJPEG_LIBS := $(shell pkg-config --libs libturbojpeg 2>/dev/null || echo -lturbojpeg)

all: jpgpreview

jpgpreview: jpgpreview.c
	$(CC) -O2 -Wall $(CFLAGS) $(TURBOJPEG_CFLAGS) -o $@ $< $(LDFLAGS) $(TURBOJPEG_LIBS)

clean:
	rm -f jpgpreview

.PHONY: all clean
