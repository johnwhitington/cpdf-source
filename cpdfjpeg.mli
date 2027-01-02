(** JPEG Utilities *)

(** Return the width and height of a JPEG of any kind, including progressive.
Raises an error if the data is not a JPEG, or the dimensions cannot be found. *)
val jpeg_dimensions : Pdfio.bytes -> int * int

(** As [jpeg_dimensions], but returning also the number of colour components. *)
val jpeg_info : Pdfio.bytes -> int * int * int

(** True if a JPEG has an Adobe APP14 marker. By convention, the colour values
in a CMYK JPEG with this marker are inverted. *)
val jpeg_has_adobe_marker : Pdfio.bytes -> bool

(** The Exif orientation of a JPEG, from 1 to 8. This is 1 (upright) if there is
none, or it cannot be read. *)
val jpeg_orientation : Pdfio.bytes -> int

(** The horizontal and vertical resolution of a JPEG in dots per inch, if given. *)
val jpeg_resolution : Pdfio.bytes -> (float * float) option
