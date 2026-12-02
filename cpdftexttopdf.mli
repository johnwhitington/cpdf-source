(** Text to PDF *)

(** Typeset a text file as a PDF. *)
val typeset :
  process_struct_tree:bool ->
  ?subformat:Cpdfua.subformat ->
  ?title:string ->
  papersize:Pdfpaper.t ->
  ?margin:float ->
  font:Cpdfembed.cpdffont ->
  fontsize:float ->
  colour:Cpdfutil.colour ->
  opacity:float ->
  linespacing:float ->
  linewidth:float ->
  outline:bool ->
  Pdfio.bytes ->
  Pdf.t

(** Typeset just one page, with resources in the PDF but not added to its page
    tree. Used for generating annotation appearances only. If [split_long_words]
    is true, words too long for a line are split between characters. *)
val typeset_fake_pages :
  ?split_long_words:bool ->
  Pdf.t ->
  papersize:Pdfpaper.t ->
  ?margin:float ->
  font:Cpdfembed.cpdffont ->
  fontsize:float ->
  colour:Cpdfutil.colour ->
  opacity:float ->
  linespacing:float ->
  linewidth:float ->
  outline:bool ->
  Pdfio.bytes ->
  Pdfpage.t list
