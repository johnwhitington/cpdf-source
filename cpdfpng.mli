(** Read PNG files *)

(** PNG files, represented only to the extent required to insert as PDF image objects *)
type t =
  {width : int;
   height : int;
   bitdepth : int;
   colortype : int;
   palette : Pdfio.bytes option; (** PLTE chunk *)
   transparency : Pdfio.bytes option; (** tRNS chunk *)
   idat : Pdfio.bytes}

(** Read a PNG for inclusion in a PDF file. The image data returned is never
interlaced. Palette and interlaced PNGs are rejected unless [importing] is set. *)
val read_png : importing:bool -> Pdfio.input -> t

(** Write a PNG. *)
val write_png : t -> Pdfio.output -> unit

(** The horizontal and vertical resolution of a PNG in dots per inch, if given. *)
val png_resolution : Pdfio.bytes -> (float * float) option
