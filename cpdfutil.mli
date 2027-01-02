(** Utilities *)

(** Turns Cpdf's progress-printing system on or off. *)
val progress : bool ref

(** Print a progress line. E.g "Loading file foo.pdf" with a newline. *)
val progress_line : string -> unit

(** Print a progress line with no line ending. *)
val progress_line_no_end : string -> unit

(** Begin page progress - prints the page number. *)
val progress_page : int -> unit

(** End page progress - prints a full stop. *)
val progress_endpage : unit -> unit

(** Print just a newline, for example when ending a page sequence. *)
val progress_done : unit -> unit

(** Remove a dictionary entry. *)
val remove_dict_entry : Pdf.t -> string -> Pdf.pdfobject option -> unit

(** Replace a dictionary entry. *)
val replace_dict_entry : Pdf.t -> string -> Pdf.pdfobject -> Pdf.pdfobject option -> unit

(** Check for injectable characters in a string, and error out if so. *)
val check_injectible : string -> unit

(** The page label, in UTF8, of the given page number. Raises [Not_found] if there
is no label. *)
val utf8_page_label : Pdfpagelabels.t list -> int -> string

(** PDF colours *)
type colour =
  Grey of float
| RGB of float * float * float
| CMYK of float * float * float * float

(** Build a colour operation for filling with the given colour. *)
val colour_op : colour -> Pdfops.t

(** Build a colour operation for stroking with the given colour. *)
val colour_op_stroke : colour -> Pdfops.t

(** Justification of multiline text *)
type justification =
  | LeftJustify
  | CentreJustify
  | RightJustify

(** [copy_encryption ~from pdf] gives [pdf] the saved encryption and /ID of
[from], so that [-recrypt] re-encrypts [pdf] as [from] was encrypted. For a
document made from [from], for example by merging. *)
val copy_encryption : from:Pdf.t -> Pdf.t -> unit

(** [effective_box pdf page name] is the box [name] (e.g "/TrimBox") of the
page, with the defaults of the PDF standard: a missing /CropBox is the
/MediaBox, and a missing /BleedBox, /TrimBox or /ArtBox is the /CropBox. [None]
if the box is missing and is not one of these. *)
val effective_box : Pdf.t -> Pdfpage.t -> string -> Pdf.pdfobject option
