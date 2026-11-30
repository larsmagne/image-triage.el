/* jpgpreview -- write an embedded thumbnail or preview of a JPEG to stdout.

   Usage: jpgpreview [-r] thumb|preview FILE

   thumb    the small Exif thumbnail (IFD1, typically 160x120)
   preview  the large MPF preview ("Large Thumbnail", VGA or full HD)
   -r       rotate/flip the output to match the main image's Exif
            Orientation tag.  The transform is lossless (libjpeg-turbo),
            partial edge blocks are trimmed (at most 15 pixels), and
            metadata is dropped from the result so viewers won't rotate
            it a second time.

   Exit status: 0 = written to stdout, 1 = not present, 2 = error/usage.

   Build (Debian: apt install libturbojpeg0-dev):
     cc -O2 -Wall -o jpgpreview jpgpreview.c -lturbojpeg  */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <sys/stat.h>
#include <turbojpeg.h>

static int le;			/* byte order of the current TIFF block */

static uint32_t
g16 (const unsigned char *p)
{
  return le ? (uint32_t) p[0] | p[1] << 8 : (uint32_t) p[0] << 8 | p[1];
}

static uint32_t
g32 (const unsigned char *p)
{
  return le
    ? (uint32_t) p[0] | p[1] << 8 | p[2] << 16 | (uint32_t) p[3] << 24
    : (uint32_t) p[0] << 24 | p[1] << 16 | p[2] << 8 | p[3];
}

/* Check TIFF header at T (N bytes long) and set byte order.  */
static int
tiff_header (const unsigned char *t, size_t n)
{
  if (n < 8)
    return 0;
  if (t[0] == 'I' && t[1] == 'I')
    le = 1;
  else if (t[0] == 'M' && t[1] == 'M')
    le = 0;
  else
    return 0;
  return 1;
}

/* Parse an Exif TIFF block at T: the Orientation tag from IFD0 and the
   JPEG thumbnail from IFD1.  Thumbnail offset is relative to T;
   *TLEN is 0 if there is no usable thumbnail.  */
static void
parse_exif (const unsigned char *t, size_t n, int *orient,
	    size_t *toff, size_t *tlen)
{
  uint32_t ifd0, cnt, next, ifd1, i, o = 0, l = 0;

  *orient = 0;
  *tlen = 0;
  if (!tiff_header (t, n))
    return;
  ifd0 = g32 (t + 4);
  if (ifd0 > n - 2)
    return;
  cnt = g16 (t + ifd0);
  if ((size_t) ifd0 + 2 + 12 * (size_t) cnt + 4 > n)
    return;
  for (i = 0; i < cnt; i++)
    {
      const unsigned char *e = t + ifd0 + 2 + 12 * i;
      if (g16 (e) == 0x0112 && g16 (e + 2) == 3)	/* Orientation, SHORT */
	{
	  uint32_t v = g16 (e + 8);
	  if (v >= 1 && v <= 8)
	    *orient = v;
	}
    }
  next = ifd0 + 2 + 12 * cnt;
  ifd1 = g32 (t + next);
  if (ifd1 == 0 || ifd1 > n - 2)
    return;
  cnt = g16 (t + ifd1);
  if ((size_t) ifd1 + 2 + 12 * (size_t) cnt > n)
    return;
  for (i = 0; i < cnt; i++)
    {
      const unsigned char *e = t + ifd1 + 2 + 12 * i;
      uint32_t tag = g16 (e), type = g16 (e + 2);
      uint32_t val = type == 3 ? g16 (e + 8) : g32 (e + 8);
      if (tag == 0x0201)
	o = val;
      else if (tag == 0x0202)
	l = val;
    }
  if (o == 0 || l < 4 || o > n || l > n - o
      || t[o] != 0xFF || t[o + 1] != 0xD8)
    return;
  *toff = o;
  *tlen = l;
}

/* Find the largest MPF "Large Thumbnail" image.  Offsets are relative
   to T (the MP endian field), as the MPF spec defines them.  */
static int
find_mpf_preview (const unsigned char *t, size_t n, size_t *off, size_t *len)
{
  uint32_t ifd, cnt, i, j, best_o = 0, best_l = 0;

  if (!tiff_header (t, n))
    return 0;
  ifd = g32 (t + 4);
  if (ifd > n - 2)
    return 0;
  cnt = g16 (t + ifd);
  if ((size_t) ifd + 2 + 12 * (size_t) cnt > n)
    return 0;
  for (i = 0; i < cnt; i++)
    {
      const unsigned char *e = t + ifd + 2 + 12 * i;
      uint32_t count, vo;
      if (g16 (e) != 0xB002)	/* MP Entry */
	continue;
      count = g32 (e + 4);
      vo = g32 (e + 8);
      if (vo > n || count > n - vo)
	return 0;
      for (j = 0; j + 16 <= count; j += 16)
	{
	  const unsigned char *m = t + vo + j;
	  uint32_t type = g32 (m) & 0xFFFFFF, size = g32 (m + 4),
	    o = g32 (m + 8);
	  if ((type == 0x010001 || type == 0x010002) && o != 0
	      && size > best_l)
	    {
	      best_o = o;
	      best_l = size;
	    }
	}
    }
  if (best_l == 0)
    return 0;
  *off = best_o;
  *len = best_l;
  return 1;
}

/* Read LEN bytes at POS into a new buffer, refusing ranges past EOF
   and data that doesn't start with a JPEG SOI marker.  */
static unsigned char *
read_range (FILE *f, long pos, size_t len)
{
  struct stat st;
  unsigned char *buf;

  if (len < 4 || pos < 0 || fstat (fileno (f), &st) != 0
      || (uintmax_t) pos + len > (uintmax_t) st.st_size
      || fseek (f, pos, SEEK_SET) != 0)
    return NULL;
  buf = malloc (len);
  if (!buf)
    return NULL;
  if (fread (buf, 1, len, f) != len || buf[0] != 0xFF || buf[1] != 0xD8)
    {
      free (buf);
      return NULL;
    }
  return buf;
}

int
main (int argc, char **argv)
{
  /* Exif orientation -> lossless transform that displays it upright.  */
  static const int ops[9] = {
    TJXOP_NONE, TJXOP_NONE, TJXOP_HFLIP, TJXOP_ROT180, TJXOP_VFLIP,
    TJXOP_TRANSPOSE, TJXOP_ROT90, TJXOP_TRANSVERSE, TJXOP_ROT270
  };
  static unsigned char seg[65536];
  int argi = 1, rotate = 0, want_preview, have_exif = 0, orient = 0;
  unsigned char *img = NULL;
  size_t imglen = 0, prev_len = 0;
  long prev_pos = -1;
  const char *file;
  FILE *f;
  int c, m;

  if (argi < argc && strcmp (argv[argi], "-r") == 0)
    {
      rotate = 1;
      argi++;
    }
  if (argc - argi != 2)
    goto usage;
  if (strcmp (argv[argi], "thumb") == 0)
    want_preview = 0;
  else if (strcmp (argv[argi], "preview") == 0)
    want_preview = 1;
  else
    goto usage;
  file = argv[argi + 1];

  f = fopen (file, "rb");
  if (!f)
    {
      perror (file);
      return 2;
    }
  if (getc (f) != 0xFF || getc (f) != 0xD8)
    return 1;			/* not a JPEG */

  /* Walk the header segments up to the start of the image data.  */
  for (;;)
    {
      unsigned len, plen;
      long pos;

      if (want_preview
	  ? prev_pos >= 0 && (have_exif || !rotate)
	  : have_exif)
	break;			/* have everything we need */
      if (getc (f) != 0xFF)
	break;
      do
	m = getc (f);
      while (m == 0xFF);	/* fill bytes */
      if (m == EOF || m == 0xDA || m == 0xD9)
	break;			/* start of scan / end of image */
      if (m == 0x01 || (m >= 0xD0 && m <= 0xD7))
	continue;		/* markers without a length */
      if ((c = getc (f)) == EOF)
	break;
      len = (unsigned) c << 8;
      if ((c = getc (f)) == EOF)
	break;
      len |= (unsigned) c;
      if (len < 2)
	break;
      plen = len - 2;
      pos = ftell (f);		/* start of segment payload */

      if ((m == 0xE1 && !have_exif) || (m == 0xE2 && want_preview))
	{
	  size_t off, tlen;
	  if (fread (seg, 1, plen, f) != plen)
	    break;
	  if (m == 0xE1 && plen >= 6 && memcmp (seg, "Exif\0\0", 6) == 0)
	    {
	      have_exif = 1;
	      parse_exif (seg + 6, plen - 6, &orient, &off, &tlen);
	      if (!want_preview && tlen > 0)
		{
		  img = malloc (tlen);
		  if (!img)
		    return 2;
		  memcpy (img, seg + 6 + off, tlen);
		  imglen = tlen;
		}
	    }
	  else if (m == 0xE2 && prev_pos < 0 && plen >= 4
		   && memcmp (seg, "MPF\0", 4) == 0)
	    {
	      if (!find_mpf_preview (seg + 4, plen - 4, &off, &tlen))
		break;
	      prev_pos = pos + 4 + (long) off;
	      prev_len = tlen;
	    }
	}
      else if (fseek (f, pos + plen, SEEK_SET) != 0)
	break;
    }

  if (want_preview && prev_pos >= 0)
    {
      img = read_range (f, prev_pos, prev_len);
      imglen = prev_len;
    }
  if (!img)
    return 1;

  if (rotate && orient >= 2)
    {
      tjhandle h = tjInitTransform ();
      tjtransform xf;
      unsigned char *dst = NULL;
      unsigned long dstlen = 0;

      memset (&xf, 0, sizeof xf);
      xf.op = ops[orient];
      xf.options = TJXOPT_TRIM | TJXOPT_COPYNONE;
      if (!h || tjTransform (h, img, imglen, 1, &dst, &dstlen, &xf, 0) != 0)
	{
	  fprintf (stderr, "%s: %s\n", file, tjGetErrorStr2 (h));
	  return 2;
	}
      if (fwrite (dst, 1, dstlen, stdout) != dstlen || fflush (stdout))
	return 2;
      return 0;
    }

  if (fwrite (img, 1, imglen, stdout) != imglen || fflush (stdout))
    return 2;
  return 0;

 usage:
  fprintf (stderr, "Usage: %s [-r] thumb|preview FILE\n", argv[0]);
  return 2;
}
