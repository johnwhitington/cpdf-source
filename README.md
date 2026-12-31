<img width="400" height="163" alt="cpdf logo" src="https://github.com/user-attachments/assets/af9e0a36-4bf3-49e0-b7c0-2534e7e1f0d6" />

Coherent PDF Command Line Tools Source
======================================

Cpdf is a command line tool to merge, split, encrypt, stamp, compress, redact and
edit PDF files on Windows, Mac and Linux. This repository holds its source code,
which is also an OCaml library.

**[Download the latest version](https://github.com/coherentgraphics/cpdf-binaries/releases/latest/download/cpdf-binaries-master.zip)** (Windows, Mac, Linux), or see the [cpdf-binaries](https://github.com/coherentgraphics/cpdf-binaries) repository. To build from source, see [BUILDING.md](BUILDING.md).

Examples
--------

Merge two files:

```
cpdf -merge a.pdf b.pdf -o out.pdf
```

Extract pages 1 to 3 and page 7:

```
cpdf in.pdf 1-3,7 -o out.pdf
```

Add page numbers at the bottom of each page:

```
cpdf -add-text "Page %Page of %EndPage" -bottom 20 in.pdf -o out.pdf
```

Compress a file:

```
cpdf -squeeze in.pdf -o out.pdf
```

For everything else, see the [online manual](https://coherentpdf.com/cpdfmanual/).

Features
--------

* Merge and split PDFs, keeping bookmarks intact
* Split by bookmark, page count or maximum file size
* Extract, delete, reorder, reverse and duplicate pages
* Compress files losslessly, or by reducing images
* Encrypt, decrypt and set permissions, up to AES 256
* Rotate, scale, crop and flip pages, or scale to fit
* Stamp watermarks, logos, page and Bates numbers
* Redact text, images and regions; sanitize documents
* Convert text, PNG and JPEG files to PDF
* Convert pages to images; extract images and fonts
* Edit bookmarks and build tables of contents
* Read and set metadata, page labels and page boxes
* Put several pages on one sheet, or chop pages up
* List, copy, set, flatten or remove annotations
* Add, list, extract and remove file attachments
* Repair malformed files, and detect missing fonts
* Create and verify accessible PDF/UA files
* Export PDFs to JSON, and import them again
* Draw text and graphics on new or existing PDFs
* Thicken hairlines, blacken text, make draft documents

Copyright Coherent Graphics Ltd 2026.

CPDF is distributed under the AGPL - see [LICENSE.md](LICENSE.md). If you are unable to abide
by the terms of the AGPL, you will need a commercial license.

For commercial licenses, email
[contact@coherentgraphics.co.uk](mailto:contact@coherentgraphics.co.uk) or
visit [https://www.coherentpdf.com/](https://www.coherentpdf.com/)

Keep up to date
---------------

Join the very low volume cpdf-announce mailing list:

https://groups.google.com/g/cpdf-announce/

See [CHANGES.md](CHANGES.md) for what's new in each version.

Documentation
-------------

The user manual for the command line tools is online at
[https://coherentpdf.com/cpdfmanual/](https://coherentpdf.com/cpdfmanual/), and
as [cpdfmanual.pdf](cpdfmanual.pdf) in this folder. The documentation for the cpdf OCaml library is
online at [https://coherentpdf.com/cpdf/](https://coherentpdf.com/cpdf/).

Acknowledgments
---------------

The file [cpdfxmlm.ml](cpdfxmlm.ml) was written by Daniel Bünzli.

The file [cpdfyojson.ml](cpdfyojson.ml) was written by Martin Jambon and others.

The files [gpc.c](gpc.c) and [gpc.h](gpc.h) were written by Alan Murta.

The files [saslprep.c](saslprep.c), [saslprep.h](saslprep.h),
[unicode_norm.c](unicode_norm.c), [unicode_norm.h](unicode_norm.h) and
[unicode_norm_table.h](unicode_norm_table.h), and parts of
[postgres_fe.h](postgres_fe.h), are from PostgreSQL, Copyright (c) 1996-2026,
PostgreSQL Global Development Group, and Copyright (c) 1994, The Regents of
the University of California. See [postgres_fe.h](postgres_fe.h) for details.
They are distributed under the PostgreSQL Licence:

```
PostgreSQL Database Management System
(also known as Postgres, formerly known as Postgres95)

Portions Copyright (c) 1996-2026, PostgreSQL Global Development Group

Portions Copyright (c) 1994, The Regents of the University of California

Permission to use, copy, modify, and distribute this software and its
documentation for any purpose, without fee, and without a written agreement
is hereby granted, provided that the above copyright notice and this
paragraph and the following two paragraphs appear in all copies.

IN NO EVENT SHALL THE UNIVERSITY OF CALIFORNIA BE LIABLE TO ANY PARTY FOR
DIRECT, INDIRECT, SPECIAL, INCIDENTAL, OR CONSEQUENTIAL DAMAGES, INCLUDING
LOST PROFITS, ARISING OUT OF THE USE OF THIS SOFTWARE AND ITS
DOCUMENTATION, EVEN IF THE UNIVERSITY OF CALIFORNIA HAS BEEN ADVISED OF THE
POSSIBILITY OF SUCH DAMAGE.

THE UNIVERSITY OF CALIFORNIA SPECIFICALLY DISCLAIMS ANY WARRANTIES,
INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY
AND FITNESS FOR A PARTICULAR PURPOSE.  THE SOFTWARE PROVIDED HEREUNDER IS
ON AN "AS IS" BASIS, AND THE UNIVERSITY OF CALIFORNIA HAS NO OBLIGATIONS TO
PROVIDE MAINTENANCE, SUPPORT, UPDATES, ENHANCEMENTS, OR MODIFICATIONS.
```

Unicode Data Files are under the [Unicode Inc. License
agreement](cpdfunicodedata.source.ml).

The error descriptions for -verify "PDF/UA-1(matterhorn)" come from the PDF
Association, and are licensed under the [Creative Commons Attribution 4.0
International license](https://creativecommons.org/licenses/by/4.0/).

See also original copyright and/or license statements in `cpdfxmlm.ml*`,
`cpdfyojson.ml*`, `cpdfua.ml`, `cpdfunicodedata.*`, `saslprep.*`,
`unicode_norm*`, `postgres_fe.h`, and `compressor`.

PDF/UA support in Cpdf was implemented under NLnet grant 2023-12-031.

Redaction support in Cpdf is being implemented under NLnet grant 2025-10-235.

Contact
-------

[contact@coherentgraphics.co.uk](mailto:contact@coherentgraphics.co.uk)

Sponsorship
---

If you use cpdf under the AGPL and find it useful, please consider
[sponsoring its development](https://github.com/sponsors/johnwhitington) on
GitHub. Sponsorship is entirely voluntary and does not grant a commercial
license. If you need one, see above.
