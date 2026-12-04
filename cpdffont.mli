(** Fonts *)

(** {2 Listing fonts} *)

(** Print font list to stdout *)
val print_fonts : ?json:bool -> Pdf.t -> int list -> unit

(** Return font list. Page number, name, subtype, basefont, encoding, font (direct).  *)
val list_fonts : Pdf.t -> int list -> (int * string * string * string * string * Pdf.pdfobject) list

(** Return font list in JSON format *)
val json_fonts : Pdf.t -> int list -> Cpdfyojson.Safe.t

(** {2 Miscellany} *)

(** Embed missing fonts *)
val embed_missing_fonts : string -> bool -> string -> string -> unit

(** Copy a font *)
val copy_font : Pdf.t -> string -> int -> int list -> Pdf.t -> Pdf.t

(** Report missing fonts *)
val missing_fonts : ?l:(int * string * string * string * string) list ref -> Pdf.t -> int list -> unit

(** Return missing fonts *)
val missing_fonts_return : Pdf.t -> int list -> (int * string * string * string * string) list

(** Print a font table to Standard Output, given the font's resource name
    (e.g /F0, or /X1/F0 for a font in a Form XObject) or base font name (e.g
    /Times-Italic), and the page number. *)
val print_font_table : Pdf.t -> string -> int -> unit

(** Extract a font file to disk, given the page number and the font's
    resource name or base font name, as for [print_font_table]. *)
val extract_fontfile : int -> string -> string -> Pdf.t -> unit

(** Remove fonts from a document. *)
val remove_fonts : Pdf.t -> Pdf.t
