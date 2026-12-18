(** Miscellany *)

(** Make all lines in the PDF at least a certain thickness. *)
val thinlines : int list -> float -> Pdf.t -> Pdf.t

(** Make all text on certain pages black. *)
val blacktext : Cpdfutil.colour -> int list -> Pdf.t -> Pdf.t

(** Make all lines on certain pages black. *)
val blacklines : Cpdfutil.colour -> int list -> Pdf.t -> Pdf.t

(** Make all fills on certain pages black. *)
val blackfills : Cpdfutil.colour -> int list -> Pdf.t -> Pdf.t

(** Change all text to rendering mode 0 (filled). *)
val reveal_hidden_text : int list -> Pdf.t -> Pdf.t

(** Append page content. The first boolean is true if prepending rather than
    appending, the second true for fast mode. *)
val append_page_content : string -> bool -> bool -> int list -> Pdf.t -> Pdf.t

(** The same, but a different string is supplied for each page (and so, no range is required.) *)
val append_page_content_multiple : string list -> bool -> bool -> Pdf.t -> Pdf.t

(** The same, but operations are provided instead of strings. *)
val append_page_content_multiple_ops : Pdfops.t list list -> bool -> bool -> Pdf.t -> Pdf.t

(** Print a dictionary entry. *)
val print_dict_entry : utf8:bool -> Pdf.t -> string -> unit

(** Get dictionary entries in JSON format *)
val get_dict_entries : utf8:bool -> Pdf.t -> string -> Pdfio.bytes

(** Remove clipping. *)
val remove_clipping : Pdf.t -> int list -> Pdf.t 

(** Join the content streams of each page in the range into one, parsing and
rewriting the content. Pages with the same content streams share the result. *)
val join_content_streams : Pdf.t -> int list -> Pdf.t

(** Remove comments from all page content, form XObjects (including annotation
appearance streams), tiling patterns and Type 3 glyph descriptions. Content
streams shared between pages stay shared. *)
val remove_page_comments : Pdf.t -> Pdf.t

(** Find an object from an objspec. Raises an error if the chain is not found. *)
val find_obj : Pdf.t -> string -> Pdf.pdfobject

(** [replace_stream pdf objspec filename] replaces the stream at [objspec] with the contents of [filename]. *)
val replace_stream : Pdf.t -> string -> string -> unit

(** [replace_obj pdf objspec obj] replace the object at [objspec] (which must exist) with [obj]. *)
val replace_obj : Pdf.t -> string -> Pdf.pdfobject -> unit

(** [remove_obj pdf objspec] removes the object described by the object specification. *)
val remove_obj : Pdf.t -> string -> unit

(** Remove marked content operators from all content streams. *)
val remove_marked_content : Pdf.t -> int list -> Pdf.t
