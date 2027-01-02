(** Images *)

(** Print info when processing image. *)
val debug_image_processing : bool ref

(** Extract images. *)
val extract_images :
  merge_masks:bool -> inline:bool -> ?raw:bool -> ?path_to_p2p:string -> ?path_to_im:string ->
  bool -> bool -> Pdf.t -> int list -> string -> unit

(** Extract single image. *)
val extract_single_image :
  merge_masks:bool -> ?raw:bool -> ?path_to_p2p:string -> ?path_to_im:string ->
  Pdf.t -> int -> string -> unit

(** Report image resolutions. *)        
val image_resolution : inline:bool -> Pdf.t -> int list -> float -> (int * string * int * int * float * float * int) list

(** Report image resolution data in JSON format. *)
val image_resolution_json : inline:bool -> Pdf.t -> int list -> float -> Pdfio.bytes

(** List images in JSON format. *)
val images : inline:bool -> Pdf.t -> int list -> Cpdfyojson.Safe.t

(** Reprocess images. See cpdfmanual.pdf for details. *)
val process :
  force:bool -> q:float -> qlossless:float -> qlossless2000:float -> onebppmethod:string -> jbig2_lossy_threshold:float ->
  length_threshold:int -> percentage_threshold:float -> pixel_threshold:int ->
  dpi_threshold:float -> factor:float -> interpolate:bool ->
  jpeg_to_jpeg_scale:float -> jpeg_to_jpeg_dpi:float ->
  path_to_jbig2dec:string -> path_to_jbig2enc:string -> path_to_convert:string -> int list -> Pdf.t -> unit

(** Redact an image. Returns success or failure. *)
val redact :
  Pdf.t -> objnum:int -> path_to_jbig2dec:string -> path_to_convert:string -> path_to_jbig2enc:string -> color:Cpdfutil.colour -> path:(float * float * float * float) -> bool

(**/**)
type dpi =
  | AutoDPI
  | DPI of float
val image_of_input : ?subformat:Cpdfua.subformat -> ?title:string -> ?orientation:(Pdfio.bytes -> int) -> ?dpi:dpi -> ?file_resolution:(Pdfio.bytes -> (float * float) option) -> process_struct_tree:bool -> (Pdf.t -> Pdfio.bytes -> Pdf.pdfobject * (int * Pdf.pdfobject) list) -> Pdfio.input -> Pdf.t
val obj_of_jpeg_data : Pdfio.bytes -> Pdf.pdfobject * (int * Pdf.pdfobject) list
val obj_of_png_data : importing:bool -> Pdf.t -> Pdfio.bytes -> Pdf.pdfobject * (int * Pdf.pdfobject) list
val jbig2_resolution : Pdfio.bytes -> (float * float) option
val obj_of_jbig2_data : ?global:Pdfio.bytes -> Pdfio.bytes -> Pdf.pdfobject * (int * Pdf.pdfobject) list
val obj_of_jpeg2000_data : Pdfio.bytes -> Pdf.pdfobject * (int * Pdf.pdfobject) list
val recompress_1bpp_jbig2_lossless :
  ?jbig2dec:string ->
  force:bool ->
  pixel_threshold:int ->
  length_threshold:int ->
  path_to_jbig2enc:string ->
  Pdf.t ->
  Pdf.pdfobject ->
  Pdf.pdfobject ->
  (Pdf.pdfobject * Pdf.stream) ref ->
  unit
