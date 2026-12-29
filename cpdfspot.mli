(** Spot colours *)

(** List the names of spot colours to Standard Output, once each, one per line. *)
val list_spot_colours : Pdf.t -> unit

(** Remove a spot colour, given its name (e.g "/Varnish"), by editing colour
space objects in place. Page content is not altered. Returns [false] if there is
no such spot colour. Raises [Pdf.PDFError] if a colour space using it is
malformed or cannot be processed. *)
val remove_spot_colour : Pdf.t -> string -> bool
