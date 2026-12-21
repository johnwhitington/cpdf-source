(** Cpdfcommand draw control *)

(** The kind of the current font. *)
type font =
  | StandardFont of Pdftext.standard_font
  | EmbeddedFont of string
  | OtherFont of string

(** The current font settings, also used by Cpdfcommand outside drawing. *)
val font : font ref
val fontname : string ref
val fontsize : float ref
val fontencoding : Pdftext.encoding ref
val embedstd14 : string option ref
val indent : float option ref

(** True when in drawing mode. Font changes then add a font pack to the drawing. *)
val drawing : bool ref

(** Reset all of the above to their defaults. *)
val reset_font_state : unit -> unit

val embed_font : unit -> Cpdfembed.cpdffont
val setfont : string -> unit
val ttfs : (string, (string * Cpdfembed.cpdffont)) Hashtbl.t
val loadttf : string -> unit
val loadttfseparate : string -> string -> unit
val fontpack_initialised : bool ref
val drawops : (string * Cpdfdraw.drawops list) list ref
val addop : Cpdfdraw.drawops -> unit
val parse_colour : string -> Cpdfutil.colour
val addtag : string -> unit
val addstag : string -> unit
val endtag : unit -> unit
val endstag : unit -> unit
val autotags : bool -> unit
val eltinfo : string -> Pdf.pdfobject -> unit
val endeltinfo : string -> unit
val addnamespace : string -> unit
val setrolemap : string -> unit
val artifact : unit -> unit
val endartifact : unit -> unit
val autoartifacts : bool -> unit
val addrect : string -> unit
val addto : string -> unit
val addline : string -> unit
val addbezier : string -> unit
val addbezier23 : string -> unit
val addbezier13 : string -> unit
val addcircle : string -> unit
val setstroke : string -> unit
val setfill : string -> unit
val stroke : unit -> unit
val fill : unit -> unit
val fillevenodd : unit -> unit
val strokefill : unit -> unit
val strokefillevenodd : unit -> unit
val clip : unit -> unit
val clipevenodd : unit -> unit
val closepath : unit -> unit
val setthickness : string -> unit
val setcap : string -> unit
val setjoin : string -> unit
val setmiter : string -> unit
val setdash : string -> unit
val push : unit -> unit
val pop : unit -> unit
val setmatrix : string -> unit
val setmtranslate : string -> unit
val setmrotate : string -> unit
val setmscale : string -> unit
val setmshearx : string -> unit
val setmsheary : string -> unit
val xobjbbox : string -> unit
val startxobj : string -> unit
val endxobj : unit -> unit
val usexobj : string -> unit
val addjpeg : ?data:Pdfio.rawbytes -> path_to_im:string -> string -> unit
val addjpeg2000 : ?data:Pdfio.rawbytes -> string -> unit
val addpng : Pdf.t -> ?data:Pdfio.rawbytes -> string -> unit
val addimage : string -> unit
val addopacity : float -> unit
val addsopacity : float -> unit
val addbt : unit -> unit
val addet : unit -> unit
val addnewpage : unit -> unit
val addleading : float -> unit
val addcharspace : float -> unit
val addwordspace : float -> unit
val addtextscale : float -> unit
val addrendermode : int -> unit
val addrise : float -> unit
val addnewline : unit -> unit
val add_default_fontpack : string -> unit
val addtext : string -> unit
val addspecialtext : string -> unit
val addpara : string -> unit
val addparas : string -> unit

(** This is the beginnings of separation between cpdfcommand and cpdfdraw when
    drawing, for use in cpdflib. It is presently undocumented. *)
