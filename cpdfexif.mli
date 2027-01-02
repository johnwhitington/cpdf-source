(** Read Exif data *)

(** In both functions, the Exif data, which begins with its TIFF header, runs from
the first position given up to, but not including, the second. *)

(** The orientation, from 1 to 8. This is 1 (upright) if there is none, or it
cannot be read. *)
val orientation : Pdfio.bytes -> int -> int -> int

(** The horizontal and vertical resolution in dots per inch, if given. *)
val resolution : Pdfio.bytes -> int -> int -> (float * float) option
