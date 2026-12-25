(** Page labels *)

(** Add page labels. The prefix, if any, is a PDF text string, not UTF8. *)
val add_page_labels :
  Pdf.t -> bool -> Pdfpagelabels.labelstyle -> string option -> int -> int list -> unit

(** Add page labels in JSON format. *)
val add_page_labels_json :
  Pdf.t -> Cpdfyojson.Safe.t -> unit
