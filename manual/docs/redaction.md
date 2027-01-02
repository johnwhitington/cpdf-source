---
description: "Redact PDF files from the command line with cpdf: remove whole pages or selected content, apply redaction annotations, and sanitize metadata."
---

# Redaction

<div class="synopsis" markdown>

```
cpdf -redact
     [-redact-structure remove,all] [-redact-bookmarks remove,page]
     [-redact-links remove,page] in.pdf [<range>] -o out.pdf
```

```
cpdf -redact-shape <rectangle> [application options]
     in.pdf [<range>] -o out.pdf
```

```
cpdf -redact-apply [application options] in.pdf [<range>] -o out.pdf
cpdf -redact-apply-type <type> [application options] in.pdf [<range>] -o out.pdf
```

```
cpdf -annotate <rectangle> [annotation options] in.pdf -o out.pdf
```

```
cpdf -remove-search-index in.pdf -o out.pdf
cpdf -remove-marked-content in.pdf [<range>] -o out.pdf
cpdf -remove-acroform in.pdf -o out.pdf
cpdf -remove-struct-tree in.pdf -o out.pdf
cpdf -ocg-remove in.pdf -o out.pdf
```

**Document sanitization:**

```
cpdf -sanitize in.pdf -o out.pdf
```

**Redaction application options:**

- `-color <color>` — See [Text and Stamps](text-and-stamps.md) for color specifications
- `-opacity <n>` — See [Text and Stamps](text-and-stamps.md)
- `-linewidth <n>` — See [Text and Stamps](text-and-stamps.md)
- `-underneath` — See [Text and Stamps](text-and-stamps.md)
- `-outline` — See [Text and Stamps](text-and-stamps.md)
- `-jbig2dec <path>` — When chopping images only
- `-jbig2enc <path>` — When chopping images only
- `-im <path>` — When chopping images only
- `-redact-no-show`
- `-redact-text [remove|leave],[touches|encloses|covers<n>]`
- `-redact-images [remove|chop|leave],[touches|encloses|covers<n>]`
- `-redact-inline-images [remove|leave],[touches|encloses|covers<n>]`
- `-redact-vectors [remove|leave],[touches|encloses|covers<n>]`
- `-redact-annotations [remove|leave],[touches|encloses|covers<n>]`
- `-redact-bookmarks [remove|leave],[page|touches]`
- `-redact-links [remove|leave],[page|touches]`
- `-redact-structure [remove|leave],[all|innermost|containing]`
- `-redact-apply-appearance`
- `-redact-invert`
- `-redact-sanitize`

**Redaction annotation creation options:**

- `-redact-color <color>` — See [Text and Stamps](text-and-stamps.md) for color specifications
- `-redact-outline-color <color>` — See [Text and Stamps](text-and-stamps.md)
- `-redact-text-color <color>` — See [Text and Stamps](text-and-stamps.md)
- `-redact-opacity` — Opacity for redaction fill and outline (see below for text opacity)
- `-redact-overlay <text>`
- `-redact-repeat`
- `-redact-auto-size`
- `-font <font>`
- `-font-size <n>`
- `-opacity <n>`
- `-line-spacing <n>`
- `-outline`
- `-linewidth <n>`

</div>

Redaction removes content from a PDF, erasing it entirely rather than
merely covering it up.

## The redaction landscape

Before listing the commands Cpdf provides for different kinds of
redaction it's important to define our terms and investigate the whole
space of redaction possibilities.

### Redaction before computers and with computers

Before computers, documents would be redacted by physically covering
unwanted content, for example with a black marker pen. After the
invention of the photocopier, redaction of multiple copies became
easier, and redaction as a whole more secure - the photocopied version
making it impossible to retrieve the redacted text.

Most tasks became easier in the computer age. Redaction with a computer
is actually harder - to redact a PDF for example, we need to process its
content and internal data structures carefully to not only remove the
visual appearance of the unwanted parts but also cut out any metadata
which might allow an opponent to reconstruct some or all of the
original.

### Rasterization vs Structural redaction

There are broadly two ways to redact a PDF after identifying the areas
to redact. One is to rasterize (turn into images) the whole PDF whilst
blacking-out the appropriate areas of the images. We can throw away the
rest of the PDF visual page structure and directly substitute the
rasterized image. In fact, for the best security, we can go further and
throw away the whole PDF, making a new one consisting only of the images
and no metadata. The disadvantage is that this removes even metadata we
want to keep, and that the PDF is no longer scalable. It would typically
not be a valid PDF/UA file, and may fail many other archival validation
and usability tests.

The alternative approach is structural redaction - to carefully remove
each and every part of the document which contains data affecting not
just the visual appearance of the areas we wish to redact but all
metadata associated with them. We do so without removing any more data
than is required, so as to retain compliance with standards such as
PDF/UA, keeping the interactive facilities of the PDF intact exactly as
far as is possible.

### The redaction workflow

Redaction of PDFs is typically done by marking up the areas to be
redacted as "redaction annotations". These can be altered at will,
commented upon by others, and added or removed. When the final set of
redaction annotations is set in stone, the redactions can be applied,
removing the content and sanitizing metadata. The content is now
unrecoverable. Cpdf supports creating and applying redaction
annotations, together with redaction without annotations.

### Redaction in Cpdf

Cpdf supports redaction by rasterization, structural redaction and
sanitization. Rasterization is dealt with by preprocessing with
`-rasterize` (including `-rasterize-remake` for the most severe case) as
described in [Images](images.md). Structural redaction and sanitization
are dealt with in this chapter:

- [Redacting whole pages](#redacting-whole-pages) describes how to
  redact whole pages by removing all their content and metadata.
- [Redacting content selectively](#redacting-content-selectively)
  describes how to redact a given rectangle on the page.
- [Applying redaction annotations](#applying-redaction-annotations)
  describes how to use pre-existing annotations to redact content across
  a PDF.
- [Creating redaction annotations](#creating-redaction-annotations)
  describes how to build our own redaction annotations, which may be
  redacted using any software.
- [Removing metadata](#removing-metadata) describes additional options
  to remove metadata associated with redacted content.
- [Sanitization](#sanitization) describes document-level sanitization
  of potentially revealing information.
- [Redaction pre-sets](#redaction-pre-sets) describes pre-sets which
  make Cpdf redaction command lines shorter and easier to manage.
- [Evidence of redaction](#evidence-of-redaction) describes ways for
  expert users to check Cpdf's redaction has succeeded.

## Redacting whole pages

To redact one or more whole pages we use `-redact`. Such pages will be emptied
of content, and any annotations and page resources removed. The page dimensions
remain the same.

`cpdf -redact in.pdf 1,2,19-end -o out.pdf`

> Redact pages 1,2 and 19-end of `in.pdf`, writing to `out.pdf`

If `-redact-structure remove,all` is added to the command, the
document's structure tree will be shorn of any parts which are marked as
relating to the now-redacted pages. We can add
`-redact-bookmarks remove,page` to remove bookmarks linking to the page
range, and `-redact-links remove,page` to remove any hyperlink in the
whole PDF pointing to any redacted page.

## Redacting content selectively

The `-redact-shape` operation allows a shape (presently just a
rectangle) to be redacted in the given page range. For example:

`cpdf -redact-shape "100 100 200 300" in.pdf 2 -o out.pdf`

> Redact rectangle on page 2 of `in.pdf`, writing to `out.pdf`

Here is the result of `cpdf -redact-shape "200 300 200 420" -redact-images chop -outline in.pdf -o out.pdf`,
which removes the text under the rectangle and overwrites the covered part of
the image with the redaction color. The `-outline` option draws just the
outline of the redaction rectangle, so we can see what has been removed:

![redact](manualimages/redact.png){: style="width:500px"}

The rectangle is given as "minx miny width height" as usual. What
content is removed, and how it is detected and processed is defined by a
number of options:

| Option | Values | Default value |
| ------ | ------ | ------------- |
| `-redact-text` | `[remove|leave],[touches|encloses|covers<n>]` | `remove,covers25` |
| `-redact-images` | `[remove|chop|leave],[touches|encloses|covers<n>]` | `leave` |
| `-redact-inline-images` | `[remove|leave],[touches|encloses|covers<n>]` | `leave` |
| `-redact-vectors` | `[remove|leave],[touches|encloses|covers<n>]` | `leave` |
| `-redact-annotations` | `[remove|leave],[touches|encloses|covers<n>]` | `leave` |

The specification is made of two parts - the first required, the second
optional. For the first, the `remove` specifier will remove matching
content, `leave` will leave the content unredacted, and `chop` - for
images only - will cut out the part of the image within the redaction area only. For
the second, the `touches` specifier will consider any content
intersecting with the redaction rectangle, whereas `encloses` will
consider only such content as is fully enclosed within the redaction
rectangle. The `covers` specifier insists the redaction rectangle cover
more than the given percentage (0 to 99) of the area of the content (e.g
`covers60` for 60%). If the second part is omitted, `touches` is assumed.
NB: Intersecting and enclosed and covers here refer to operations on the
rectangular bounding boxes of glyphs, images, paths etc. The exact shapes
are not used. In particular, the bounding box of a glyph is the width of
the glyph by the full height of the font's bounding box, which is usually
considerably taller than the visible letters. A redaction rectangle drawn
closely around a line of text may therefore cover only 40-60% of each
glyph's bounding box, which is why the default for text is the low figure
of `covers25`.

The appearance of the redaction is governed by the options `-color`
(default black, format described in [Text and Stamps](text-and-stamps.md)), `-outline` (default
filled), `-linewidth`, `-underneath`, `-opacity`, and in the alternative
`-redact-no-show` (omit the redaction appearance entirely).

The options `-jbig2enc`, `-jbig2dec`, and `-im` may be required when
`-redact-images` is in `chop` mode. The ImageMagick program is always
required; `-jbig2dec` and `-jbig2enc` only where the file contains JBIG2
images. In `remove` mode, `-jbig2dec` and `-jbig2enc` are required where
the file contains lossy JBIG2 images (those sharing JBIG2Globals data),
which are first converted to lossless JBIG2, so that no shared data from
removed images remains in the file.

## Applying redaction annotations

Annotations denoting future redactions can be added to a PDF in Adobe
Acrobat or other interactive PDF software. Cpdf can apply these
annotations to perform the redaction. To apply existing annotation
redactions:

`cpdf -redact-apply in.pdf 2 -o out.pdf`

> Apply redaction annotations on page two of `in.pdf`, writing to
`out.pdf`

The redaction application appearance options described above (`-color`,
`-opacity`, `-linewidth`, `-outline`) may be used here too. Or, if we supply `-redact-apply-appearance` the redaction
annotation's own appearance will be used instead.

If the interactive software you are using to demarcate the annotations
does not know about redaction annotations, you can use a different kind
of annotation and Cpdf will use that annotation's bounding box as the
redaction rectangle:

`cpdf -redact-apply-type /Square in.pdf 2 -o out.pdf`

> Apply Square (rectangle) annotations as if they were redaction
annotations in `in.pdf`, writing to `out.pdf`

As above, the redaction itself is controlled through the options
`-redact-text`, `-redact-images`, `-redact-inline-images`,
`-redact-vectors`, `-redact-annotations`, `-redact-bookmarks`,
`-redact-links` and `-redact-structure`.

## Creating redaction annotations

To add new redaction annotations, we may write

`cpdf -annotate "100 100 200 300" in.pdf 1 -o out.pdf`

> Add a redaction annotation to page 1 of `in.pdf`, writing to `out.pdf`

Recall that this does not redact content, merely marks it for future
redaction.

By default, the redaction shows as a black filled rectangle with a dark
red outline. We can change this with `-redact-color` and
`-redact-outline-color` and `-redact-opacity`.

We can add text to, for example, show which rule required the redaction,
with `-redact-overlay`:

`cpdf -annotate "100 100 200 300" -redact-overlay "(b) (1) (A)" in.pdf 1 -o out.pdf`

> Add a description redaction annotation to page 1 of `in.pdf`, writing to
`out.pdf`

The text colour may be changed with `-redact-text-color`. Another use of
overlay text is to add repeated text to show where text has been
redacted. We can do this by adding `-redact-repeat`. The text will be
repeated, interspersed with spaces. To auto-size the text to the width
of the redaction annotation, we can add `-redact-auto-size`. Where both
`-redact-repeat` and `-redact-auto-size` are present, the given text is
interspersed with newlines instead, each repetition scaled to fit one
line.

The following options from [Text and Stamps](text-and-stamps.md) may be used to style the text:
`-font`, `-font-size`, `-opacity`, `-line-spacing`, `-outline`,
`-linewidth`.

## Removing metadata

Even when we have removed the required page content, it may leak in
other places. For example, bookmarks or links which point to the
redacted content or in PDF/UA logical structure. Cpdf provides options
to be added to all redaction commands (such as `-redact-shape`) to
redact such data:

| Option | Values | Default value |
| ------ | ------ | ------------- |
| `-redact-bookmarks` | `[remove|leave],[page|touches]` | `leave` |
| `-redact-links` | `[remove|leave],[page|touches]` | `leave` |
| `-redact-structure` | `[remove|leave],[all|innermost|containing]` | `leave` |


For example, to remove bookmarks which link to the redacted areas, use
`-redact-bookmarks remove,touches`. To remove links from other pages
which point to anywhere on the page where content has been redacted, use
`-redact-links remove,page`.

To erase structure content (which may include the same text as text on
the page content itself) we use `-redact-structure`. Structure item text
is the `/Alt`, `/ActualText`, `/E` and `/T` entries of both the
structure elements and the marked content in the page content. The
`remove,all` specification erases all structure item text on the page,
and in all ancestors in the structure tree of the structure items on the
page. The `remove,containing` removes all structure item text enclosing
the redacted content, together with that in all its ancestors in the
structure tree. The `remove,innermost` removes just the innermost
enclosing structure item. Since PDF/UA requires figures and formulae to
have alternative text, theirs is replaced with the word `Redacted` rather
than being removed. The structure is left intact, so PDF/UA compliance
is preserved, but any text which has been redacted will be removed also
from the structure.

Three other options can help to remove metadata from a file where it
might contain information we do not wish to release. To remove the
search index:

`cpdf -remove-search-index in.pdf -o out.pdf`

> Remove the proprietary Adobe search index from a document

To remove marked content, proprietary or otherwise from all content
streams in the document (NB: will void PDF/UA status).

`cpdf -remove-marked-content in.pdf -o out.pdf`

> Remove all marked content from PDF streams.

To remove the structure tree wholesale (NB: will void PDF/UA status):

`cpdf -remove-struct-tree in.pdf -o out.pdf`

> Remove all marked content from PDF streams.

To remove any AcroForm from the document:

`cpdf -remove-acroform in.pdf -o out.pdf`

> Remove AcroForm.

And one more from elsewhere in this manual:

`cpdf -ocg-remove in.pdf -o out.pdf`

> Remove the optional content structure from a document. See [Optional Content Groups](optional-content-groups.md)
for details.

## Sanitization

The -sanitize operation performs a number of operations to remove identifying
data from a PDF in one go:

`cpdf -sanitize in.pdf -o out.pdf`

> Sanitize a document

The operations are:

- Remove attached files
- Remove page comments
- Remove JavaScript
- Remove all XMP metadata
- Remove plain metadata (title, author etc.)
- Remove thumbnails
- Remove link annotations
- Remove invisible text

The direct Cpdf equivalent is:

`cpdf in.pdf -remove-files AND -remove-page-comments AND -remove-javascript AND -remove-all-metadata AND -set-title "" AND -set-author "" AND -set-subject "" AND -set-keywords "" AND -set-creator "" AND -set-producer "" AND -set-create "now" AND -set-modify "now" AND -remove-thumbnails AND -remove-annotations -annot-type /Link AND -remove-all-text -only-invisible -o out.pdf`

Alternatively, sanitization may be performed during redaction by adding `-redact-sanitize` to the command line when using `-redact`, `-redact-shape`, `-redact-apply` or `-redact-apply-type`.

## Redaction pre-sets

We can use `-redact-preset <presets>` as a shorthand for common
combinations of the options already introduced:

    all-content:
      -redact-vectors "remove,touches"
      -redact-images "remove,touches"
      -redact-inline-images "remove,touches"
      -redact-annotations "remove,touches"

    all-content-scan:
      -redact-vectors "remove,touches"
      -redact-images "chop"
      -redact-inline-images "remove,touches"
      -redact-annotations "remove,touches"

    process-metadata:
      -redact-bookmarks "remove,touches"
      -redact-links "remove,touches"
      -redact-structure "remove,innermost"

    sanitize:
      -redact-sanitize

For example:

`cpdf -redact-apply -redact-preset "all-content,process-metadata" in.pdf -o out.pdf`

> Redact a document with presets.

## Evidence of redaction

There are several ways to check that redaction has proceeded as we would
have wished:

Inversion

> Adding `-redact-invert` and writing to another PDF will keep all
  objects redaction would lose, and lose all objects redaction would
  keep. Each object (image, vector, glyph) ends up only the redacted or
  inverted output (note that images are never chopped with
  `-redact-invert` the specifier `chop` is considered the same as
  `remove` in this context). Note also that `-redact-invert` is a
  debugging tool only - it has several shortcomings (for example, it
  cannot presently be used with multiple rectangles).

Page content JSON

> Page content can be extracted with `-page-content` as described in [Miscellaneous](miscellaneous.md)
  for the redacted and unredacted file, and a comparison made.

Full JSON

> To check metadata as well, we can use `-output-json` from [PDF and JSON](PDF-and-JSON.md)
  and compare the output on redacted and unredacted files.

Text extraction

> Whilst Cpdf does not yet have text extraction facilities, you can use
  another text extraction program to extract the text from the original
  file and the redacted file and check the differences.

Image extraction

> Cpdf's image listing and extraction facilities (see [Images](images.md)) may be
  used to check that images have been redacted when in `chop` mode, and
  that no hidden images or image masks have survived.

Structure tree extraction

> Cpdf's `-extract-struct-tree` (see [Accessible PDFs with PDF/UA](accessible-PDFs-with-PDFUA.md)) may be used to verify
  the erasure of text in structure tree nodes referring to redacted
  content.
