(** Embed a TrueType font in a PDF *)

(* Embed a TrueType font for the given set of unicode codepoints in the given
   encoding, adding the fontfiles to the PDF and returning a list of font objects,
   together with a unicode codepoint --> (font number in list, charcode) table *)

type t = Pdftext.font list * (int, int * int) Hashtbl.t

type cpdffont =
  PreMadeFontPack of t
| EmbedInfo of {fontfile : Pdfio.bytes; fontname : string; encoding : Pdftext.encoding}
| ExistingNamedFont

(** Build a fontpack for a Standard 14 font *)
val fontpack_of_standardfont : Pdftext.font -> t

(** Look up a unicode codepoint in a fontpack. Returns (charcode, fontnumber, font) *) 
val get_char : t -> int -> (int * int * Pdftext.font) option

(** Build a fontpack from a TrueType font and list of codepoints, embedding its fonts in the document *)
val embed_truetype :
  Pdf.t -> fontfile:Pdfio.bytes -> fontname:string -> codepoints:int list ->
  encoding:Pdftext.encoding -> t

(** Collate outputs of [get_char] with like font *)
val collate_runs : ('a * 'b * 'c) list -> ('a * 'b * 'c) list list

(** If cleared, no text is kerned. Default true. *)
val do_kern : bool ref

(** The kern between two characters, each given as a font and a charcode, in
    thousandths of the font size. Zero unless the font is a Standard 14 font, or
    was made by [embed_truetype] from a font file containing kerning data. *)
val kern : Pdftext.font * int -> Pdftext.font * int -> int

(** The sum of the kerns in some outputs of [get_char], in thousandths of the font size *)
val total_kern : (int * int * Pdftext.font) list -> int

(** The width of a UTF8 string, in thousandths of the font size, including any
    kerning. Characters not in the font are ignored, with a warning. *)
val text_width : t -> string -> float

(** The same, but building any fontpack required. Fails on [ExistingNamedFont]. *)
val text_width_of_cpdffont : cpdffont -> string -> float

(** The operator to show a string of charcodes in the given font, kerned if
    possible. If the character before is given, the first character is kerned with it. *)
val show_text : ?prev:Pdftext.font * int -> Pdftext.font -> string -> Pdfops.t

(** Collate outputs of [get_char], and return the font number and operator to
    show each run, kerned if possible. *)
val show_runs : (int * int * Pdftext.font) list -> (int * Pdfops.t) list

(** Load substitute Standard 14 font *)
val load_substitute : string -> Pdftext.standard_font -> Pdfio.bytes * string
