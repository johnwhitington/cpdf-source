---
description: "Create new PDF files from the command line with cpdf: blank documents, text files converted to PDF, and PDFs from PNG, JPEG, JPEG2000 and JBIG2 images."
---

# Creating New PDFs

<div class="synopsis" markdown>

```
cpdf -create-pdf [-create-pdf-pages <n>]
     [-create-pdf-papersize <paper size>] -o out.pdf
```

```
cpdf -typeset <text file> [-create-pdf-papersize <size>]
     [-font <font>] [-font-size <size>] [-color <color>] [-margin <n>]
     [-no-kern]
     [-opacity <n>] [-line-spacing <n>] [-outline] [-linewidth <n>]
     [-subformat <subformat>] [-title <string>] -o out.pdf
```

```
cpdf [-subformat <subformat>] [-title <string>]
     [-orient] [-dpi <n> | -dpi auto] -jpeg <filename> -o out.pdf
```

```
cpdf [-subformat <subformat>] [-title <string>]
     [-dpi <n> | -dpi auto] -png <filename> -o out.pdf
```

```
cpdf [-subformat <subformat>] [-title <string>]
     [-dpi <n> | -dpi auto] -jpeg2000 <filename> -o out.pdf
```

```
cpdf [-subformat <subformat>] [-title <string>] [-dpi <n> | -dpi auto]
     [-jbig2-global <filename>] -jbig2 <filename>
     [-jbig2-global | -jbig2-global-clear]
     [-jbig2 <filename>] ...
      -o out.pdf
```

</div>

## A new blank PDF

We can build a new PDF file, given a number of pages and a paper size.
The default is one page, A4 portrait.

`cpdf -create-pdf -create-pdf-pages 20 -create-pdf-papersize usletterportrait -o out.pdf`

The standard paper sizes are listed in [Page Sizes](pages.md#page-sizes), or
you may specify the width and height directly, as described in the same
chapter. To build new PDF/UA files, see `-create-pdf-ua-1` and
`-create-pdf-ua-2` in [Creating new PDF/UA
files](accessible-PDFs-with-PDFUA.md#drawing-pdfua-files).

The `-create-pdf` operation may appear after `AND` too, naturally:

`cpdf one.pdf AND -create-pdf AND two.pdf -o out.pdf`

## Convert a text file to PDF

A basic text to PDF convertor is included in Cpdf. It takes a UTF8 text
file (ASCII is a subset of UTF8) and typesets it ragged-right, splitting
on whitespace. Both Windows and Unix line endings are allowed.

`cpdf -typeset file.txt -create-pdf-papersize a3portrait -font Courier -font-size 10 -o out.pdf`

The standard paper sizes are listed in [Page Sizes](pages.md#page-sizes), or you may specify the
width and height directly, as described in the same chapter. The margin may be
set with `-margin`. The default is 7.5% of the page width.

To produce a PDF in PDF/UA-1 or PDF/UA-2 format add, say,
`-subformat PDF/UA-2 -title "Thesis"` to the command line.

The font may be specified as described in [Font and
Size](text-and-stamps.md#font-and-size). The default font is Times-Roman and
the default size is 12. See [Text and Stamps](text-and-stamps.md) for `-color`,
`-opacity`, `-line-spacing`, `-outline`, and `-linewidth`.

## Make a PDF from a PNG, JPEG or JPEG2000 image

Simple facilities for making PDFs from PNG and JPEG images are included
in Cpdf. The resulting file can be written out, or used for further
operations.

Any PNG file may be used:

`cpdf -png image.png -o out.pdf`

`cpdf image.png AND -add-text "My Image" -o out.pdf`

Notice that the `-png` can be omitted if your file has a standard file
extension. Almost any JPEG file, whether greyscale, RGB or CMYK, may be
used with `-jpeg` or again, with a `-jpg` or `-jpeg` extension:

`cpdf -jpeg image.jpg -o out.pdf`

JPEG files from cameras and phones are often stored sideways or upside
down, together with an Exif orientation saying how to display them. By
default, this is ignored. To obey it, so that the image is the right way
up, add `-orient` before the JPEG file on the command line:

`cpdf -orient -jpeg photo.jpg -o out.pdf`

JPEG2000 images may be used similarly, with `-jpeg2000` or alone with a
`jp2`, `jpx` or `jpf` extension:

`cpdf -jpeg2000 image.jp2 -o out.pdf`

The output file will have one point of width or height for each pixel in
the input. This is the same as a resolution of 72 dots per inch. To choose
another resolution, and so a different page size, add `-dpi` before the
image file on the command line:

`cpdf -dpi 300 -jpeg scan.jpg -o out.pdf`

To use the resolution given in the image file, use `-dpi auto`:

`cpdf -dpi auto -jpeg scan.jpg -o out.pdf`

If the file has no resolution, or an unsuitable one, 72 dots per inch is
used. The image itself is not altered.

To produce a PDF in PDF/UA-1 or PDF/UA-2 format add, say,
`-subformat "PDF/UA-2" -title "Opus"` to the command line. NB this must
appear before the image file on the command line.

## Make a PDF from one or more JBIG2 images

Cpdf can build multi-pages files from one or more PDF-appropriate JBIG2
fragments, prepared by the `jbig2enc` program. In lossless mode, there
is one JBIG2 fragment for each page:

`cpdf -jbig2 1.jbig2 -jbig2 2.jbig2 -jbig2 3.jbig2 -o out.pdf`

This produces a PDF of three pages. In lossy mode, a JBIG2Globals stream
can be added, which contains shared data for several pages:

`cpdf -jbig2-global 0.jbig2globals -jbig2 1.jbig2 -jbig2 2.jbig2 -jbig2 3.jbig2 -o out.pdf`

The `-dpi` option may be used as described above.

The `-jbig2-global` option may be used to change the JBIG2Globals stream
in use. The `-jbig2-global-clear` option may be used to cease use of a
globals stream and return to lossless mode.

To produce a PDF in PDF/UA-1 or PDF/UA-2 format add, say,
`-subformat PDF/UA-2 -title "Opus"` to the command line.
