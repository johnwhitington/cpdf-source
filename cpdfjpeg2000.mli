(** JPEG2000 Utilities *)

(** Return the width and height of a JPEG2000 (.jp2 or .jpx) image. Raises an
error if the data is not one, or the dimensions cannot be found. *)
val jpeg2000_dimensions : Pdfio.bytes -> int * int

(** The horizontal and vertical resolution of a JPEG2000 image in dots per inch,
if given. *)
val jpeg2000_resolution : Pdfio.bytes -> (float * float) option
