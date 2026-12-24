(** Experimental typesetter for cpdf *)
type element =
  Text of char list
| HGlue of float
| VGlue of float
| NewLine
| NewPage
| Font of string * Pdftext.font * float
| BeginDest of Pdfdest.t * string option
| EndDest
| BeginDocument
| Tag of string * int
| EndTag
| Outline of bool
| Linewidth of float
| Colour of Cpdfutil.colour
| Opacity of float
| Linespacing of float
| Justification of Cpdfutil.justification

type t = element list

(** Debug printing *)
val to_string : t -> string

(** Return the font width table for a given (id, font, fontsize) combination. *)
val font_widths : string -> Pdftext.font -> float -> float array

(** Font widths and kerns *)
type metrics

(** Return the font metrics for a given (id, font, fontsize) combination. *)
val font_metrics : string -> Pdftext.font -> float -> metrics

(** Calculate the width of a string, including any kerning, given font metrics
    and list of char codes. If [prev], a font and charcode, is
    given, include the kern between it and the first character. *)
val width_of_string : ?prev:Pdftext.font * int -> metrics -> char list -> float

(** The last character of a string, to give as [prev] for what follows it, or
    [prev] if the string is empty *)
val last_glyph : metrics -> (Pdftext.font * int) option -> char list -> (Pdftext.font * int) option

(** [typeset process_struct_tree lmargin rmargin tmargin bmargin papersize pdf contents] builds a
    list of pages of typeset content. If [split_long_words] is true (default
    false), a word too long to fit on a line by itself is split between
    characters over as many lines as required, rather than overhanging. *)
val typeset : ?split_long_words:bool -> process_struct_tree:bool -> float -> float -> float -> float -> Pdfpaper.t -> Pdf.t -> t -> Pdfpage.t list * (string * int) list list

(** Add artifact markers to any un-marked part of the content stream. *)
val add_artifacts : Pdfops.t list -> Pdfops.t list
