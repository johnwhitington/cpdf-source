(** Parse and subset TrueType fonts *)

(** The type of a single parsed font, including everything needed to build a PDF font. *)
type t =
  {flags : int;
   minx : int;
   miny : int;
   maxx : int;
   maxy : int;
   italicangle : int;
   ascent : int;
   descent : int;
   capheight : int;
   stemv : int;
   xheight : int;
   avgwidth : int;
   maxwidth : int;
   firstchar : int;
   lastchar : int;
   widths : int array;
   subset_fontfile : Pdfio.bytes;
   subset : int list;
   tounicode : (int, string) Hashtbl.t option;
   kern : int -> int -> int; (** Kern between two unicode codepoints, in thousandths of the font size *)
   missing : int list (** Members of [subset] for which the font has no glyph *)}

(** Parse the given TrueType font file. It will return one or more fonts. The
   first, a plain Latin font in the given encoding. Others are for the
   additional characters in the font. You should supply a subset (a list of
   unicode codepoints whose corresponding glyphs are required). *)
val parse : subset:int list -> Pdfio.bytes -> Pdftext.encoding -> t list

(** Return the list of cmaps from a font file (used for PDF/UA verification). *)
val cmaps : Pdfio.bytes -> (int * int) list
