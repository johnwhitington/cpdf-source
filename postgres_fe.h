/*
 * postgres_fe.h
 *
 * Not part of PostgreSQL. It stands in for the PostgreSQL headers which
 * saslprep.c and unicode_norm.c would otherwise include, giving only what
 * they use, so that they can be built here without the rest of PostgreSQL.
 * The functions utf8_to_unicode and unicode_to_utf8 (from PostgreSQL's
 * src/include/mb/pg_wchar.h), pg_utf_mblen and pg_utf8_islegal (from
 * src/common/wchar.c) and pg_is_ascii (from src/common/string.c) are copied
 * from PostgreSQL unchanged, but made static inline. They are under the
 * PostgreSQL Licence, given in README.md.
 *
 * saslprep.c, unicode_norm.c, saslprep.h, unicode_norm.h and
 * unicode_norm_table.h are from PostgreSQL 18.7 (src/common and
 * src/include/common), changed only in their #include lines, which are
 * marked. To update them, copy them from a newer release and make the same
 * changes. They are built with FRONTEND defined.
 */
#ifndef CPDF_POSTGRES_FE_H
#define CPDF_POSTGRES_FE_H

#ifndef FRONTEND
#define FRONTEND 1
#endif

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* Keep the exported names out of the way of a real PostgreSQL library linked
 * into the same program. */
#define pg_saslprep cpdf_pg_saslprep
#define unicode_normalize cpdf_unicode_normalize

typedef uint8_t uint8;
typedef uint16_t uint16;
typedef uint32_t uint32;
typedef uint64_t uint64;

#define lengthof(array) (sizeof (array) / sizeof ((array)[0]))
#define Assert(condition) ((void) 0)
#define unlikely(x) (x)
#define IS_HIGHBIT_SET(ch) ((unsigned char) (ch) & 0x80)
#define MaxAllocSize ((size_t) 0x3fffffff)

/* From PostgreSQL's src/include/mb/pg_wchar.h and src/common/wchar.c */
typedef unsigned int pg_wchar;

static inline pg_wchar
utf8_to_unicode(const unsigned char *c)
{
	if ((*c & 0x80) == 0)
		return (pg_wchar) c[0];
	else if ((*c & 0xe0) == 0xc0)
		return (pg_wchar) (((c[0] & 0x1f) << 6) |
						   (c[1] & 0x3f));
	else if ((*c & 0xf0) == 0xe0)
		return (pg_wchar) (((c[0] & 0x0f) << 12) |
						   ((c[1] & 0x3f) << 6) |
						   (c[2] & 0x3f));
	else if ((*c & 0xf8) == 0xf0)
		return (pg_wchar) (((c[0] & 0x07) << 18) |
						   ((c[1] & 0x3f) << 12) |
						   ((c[2] & 0x3f) << 6) |
						   (c[3] & 0x3f));
	else
		/* that is an invalid code on purpose */
		return 0xffffffff;
}

static inline unsigned char *
unicode_to_utf8(pg_wchar c, unsigned char *utf8string)
{
	if (c <= 0x7F)
	{
		utf8string[0] = c;
	}
	else if (c <= 0x7FF)
	{
		utf8string[0] = 0xC0 | ((c >> 6) & 0x1F);
		utf8string[1] = 0x80 | (c & 0x3F);
	}
	else if (c <= 0xFFFF)
	{
		utf8string[0] = 0xE0 | ((c >> 12) & 0x0F);
		utf8string[1] = 0x80 | ((c >> 6) & 0x3F);
		utf8string[2] = 0x80 | (c & 0x3F);
	}
	else
	{
		utf8string[0] = 0xF0 | ((c >> 18) & 0x07);
		utf8string[1] = 0x80 | ((c >> 12) & 0x3F);
		utf8string[2] = 0x80 | ((c >> 6) & 0x3F);
		utf8string[3] = 0x80 | (c & 0x3F);
	}

	return utf8string;
}

static inline int
pg_utf_mblen(const unsigned char *s)
{
	int			len;

	if ((*s & 0x80) == 0)
		len = 1;
	else if ((*s & 0xe0) == 0xc0)
		len = 2;
	else if ((*s & 0xf0) == 0xe0)
		len = 3;
	else if ((*s & 0xf8) == 0xf0)
		len = 4;
#ifdef NOT_USED
	else if ((*s & 0xfc) == 0xf8)
		len = 5;
	else if ((*s & 0xfe) == 0xfc)
		len = 6;
#endif
	else
		len = 1;
	return len;
}

static inline bool
pg_utf8_islegal(const unsigned char *source, int length)
{
	unsigned char a;

	switch (length)
	{
		default:
			/* reject lengths 5 and 6 for now */
			return false;
		case 4:
			a = source[3];
			if (a < 0x80 || a > 0xBF)
				return false;
			/* FALL THRU */
		case 3:
			a = source[2];
			if (a < 0x80 || a > 0xBF)
				return false;
			/* FALL THRU */
		case 2:
			a = source[1];
			switch (*source)
			{
				case 0xE0:
					if (a < 0xA0 || a > 0xBF)
						return false;
					break;
				case 0xED:
					if (a < 0x80 || a > 0x9F)
						return false;
					break;
				case 0xF0:
					if (a < 0x90 || a > 0xBF)
						return false;
					break;
				case 0xF4:
					if (a < 0x80 || a > 0x8F)
						return false;
					break;
				default:
					if (a < 0x80 || a > 0xBF)
						return false;
					break;
			}
			/* FALL THRU */
		case 1:
			a = *source;
			if (a >= 0x80 && a < 0xC2)
				return false;
			if (a > 0xF4)
				return false;
			break;
	}
	return true;
}

/* From PostgreSQL's src/common/string.c */
static inline bool
pg_is_ascii(const char *str)
{
	while (*str)
	{
		if (IS_HIGHBIT_SET(*str))
			return false;
		str++;
	}
	return true;
}

#endif
