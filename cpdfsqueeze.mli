(** Lossless compression *)

(** Compresses all streams in the PDF document which are uncompressed, using
/FlateDecode, leaving out metadata.  If the PDF is encrypted, does nothing. *)
val recompress_pdf : Pdf.t -> Pdf.t

(** Decompresses all streams in a PDF document, assuming it isn't encrypted. *)
val decompress_pdf : Pdf.t -> Pdf.t

(** The streams of a PDF document, in the order [Pdf.iter_stream] visits them. *)
val streams_of_pdf : Pdf.t -> Pdf.pdfobject list

(** Squeeze a PDF. With [~reprocess:true], operators which have no effect are
also removed from page content, Form XObjects and Type3 glyph procedures. This is
slower. *)
val squeeze : ?logto:string -> reprocess:bool -> pagedata:bool -> Pdf.t -> unit
