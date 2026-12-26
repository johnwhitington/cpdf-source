(** Detecting transparency *)

(** The page numbers, from the given range, of pages which contain transparency,
as determined by the method in Annex Q of ISO 32000-2 (PDF 2.0), except that /ca
counts only when something is filled, and /CA only when something is stroked.
Raises [Pdf.PDFError] if page content cannot be parsed. *)
val pages_with_transparency : Pdf.t -> int list -> int list
