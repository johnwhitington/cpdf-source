(* A typesetter for cpdf. A list of elements is manipulated zero or more times
   to lay it out, paginate it, and so on. It is then typeset to produce a list
   of pages.

   For now, this is just an experiment for -table-of-contents and -typeset and
   generating redaction annotation appearance streams. To be continued...
*)

(* TODO At the moment, structure tree support is limited. Cpdftoc.ml and
   Cpdftexttopdf do it by post-processing. We need to fix this, which might
   involve returning more than just a list of pages, but in fact working on the
   document. *)

(* TODO Should be able to take any box to typeset in. This papersize/margins
   combination is very limiting, for example in Cpdftoc. *)
open Pdfutil

(* Main type *)
type element =
  Text of char list (* charcodes 0..255 *)
| HGlue of float
| VGlue of float
| NewLine
| NewPage
| Font of string * Pdftext.font * float
| BeginDest of Pdfdest.t * string option
| EndDest
| BeginDocument
| Tag of string * int
| EndTag
| Outline of bool
| Linewidth of float
| Colour of Cpdfutil.colour
| Opacity of float
| Linespacing of float
| Justification of Cpdfutil.justification

let to_string_elt = function
  | Text t -> implode t
  | HGlue len -> "HGLUE" ^ string_of_float len
  | VGlue _ -> "VGLUE"
  | NewLine -> "NewLine"
  | NewPage -> "NewPage"
  | Font _ -> "Font"
  | BeginDest _ -> "BeginDest"
  | EndDest -> "EndDest"
  | BeginDocument -> "BeginDocument"
  | Tag (s, i) -> "Tag " ^ s ^ " " ^ string_of_int i
  | EndTag -> "EndTag"
  | Outline b -> "Outline " ^ string_of_bool b
  | Linewidth f -> "Linewidth " ^ string_of_float f
  | Colour c -> "Colour " ^ Pdfops.string_of_op (Cpdfutil.colour_op c)
  | Opacity f -> "Opacity " ^ string_of_float f
  | Linespacing f -> "Linespacing " ^ string_of_float f
  | Justification j ->
      "Justification " ^
      (match j with Cpdfutil.LeftJustify -> "LeftJustify" | Cpdfutil.CentreJustify -> "CentreJustify" | Cpdfutil.RightJustify -> "RightJustify")

let to_string es = fold_left (fun a b -> a ^ "\n" ^ b) "" (map to_string_elt es)

type t = element list

(* Widths for charcodes 0..255, scaled to the font size, together with the font
   and size, for kerning. *)
type metrics =
  {widths : float array;
   mfont : Pdftext.font;
   mfontsize : float}

type state =
  {mutable font : Pdftext.font option;
   mutable fontid : string option;
   mutable fontsize : float;
   mutable metrics : metrics option;
   mutable prev : (Pdftext.font * int) option; (* Preceding character, if we should kern with it. *)
   mutable xpos : float;
   mutable ypos : float;
   mutable linespacing : float;
   mutable dest : (Pdfdest.t * string option) option;
   mutable colour : Cpdfutil.colour;
   mutable outline : bool;
   mutable opacity : float;
   mutable linewidth : float;
   mutable justification : Cpdfutil.justification}

let width_table_cache = null_hash ()

let initial_state () =
  {font = None;
   fontid = None;
   fontsize = 0.;
   metrics = None;
   prev = None;
   xpos = 0.;
   ypos = 0.;
   linespacing = 1.3;
   dest = None;
   colour = Cpdfutil.Grey 0.;
   outline = false;
   opacity = 1.;
   linewidth = 1.;
   justification = Cpdfutil.LeftJustify}

(* Mark as an artifact anything not already marked. *)
let add_artifacts ops =
  let content = ref false in
  let artifact = ref false in
  let rec loop a = function
  | [] ->
      (* The end. Must end artifact if in artifact. *)
      if !artifact then rev (Pdfops.Op_EMC::a) else rev a
  | Pdfops.Op_BMC "/BeginArtifact"::t ->
      (* Convert back-channel artifact beginning. *)
      set artifact;
      loop (Pdfops.Op_BMC "/Artifact"::a) t
  | Pdfops.Op_BMC "/EndArtifact"::t ->
      (* Convert back-channel artifact ending. *)
      clear artifact;
      loop (Pdfops.Op_EMC::a) t
  | Pdfops.Op_BDC _ as h::t -> 
      (* Entering content. If in artifact, must end artifact. *)
      let a' = if !artifact then h::Pdfops.Op_EMC::a else h::a in
        set content; clear artifact; loop a' t
  | Pdfops.Op_EMC as h::t ->
      (* Exiting content. *)
      clear content;
      loop (h::a) t
  | h::t -> 
      (* A normal operation. If not in content or artifact must start artifact. *)
      let a' =
        if not (!content || !artifact) then (set artifact; h::Pdfops.Op_BMC "/Artifact"::a) else h::a
      in
        loop a' t
  in
    loop [] ops

let font_widths id f fontsize =
  match Hashtbl.find width_table_cache (id, fontsize) with
  | x -> x
  | exception Not_found ->
      let newtable =
        match f with
        | Pdftext.StandardFont (sf, encoding) ->
            Array.init
              256
              (fun x ->
                   fontsize
                *. float_of_int
                     (Pdfstandard14.textwidth false encoding sf (string_of_char (char_of_int x)))
                /. 1000.)
        | Pdftext.SimpleFont {fontmetrics = Some m} ->
            Array.map (fun x -> fontsize *. x /. 1000. ) m
        | _ -> raise (Pdf.PDFError "Cpdftype: Unsupported font")
      in
        Hashtbl.add width_table_cache (id, fontsize) newtable;
        newtable

let font_metrics id f fontsize =
  {widths = font_widths id f fontsize; mfont = f; mfontsize = fontsize}

let kern {mfont; mfontsize} prev c =
  match prev with
  | Some p -> mfontsize *. float_of_int (Cpdfembed.kern p (mfont, int_of_char c)) /. 1000.
  | None -> 0.

(* The amount by which a character advances the line, given any character before it. *)
let advance metrics prev c =
  metrics.widths.(int_of_char c) +. kern metrics prev c

let glyph metrics c = Some (metrics.mfont, int_of_char c)

(* The last character of some text, to kern with what follows. *)
let last_glyph metrics prev = function
  | [] -> prev
  | l -> glyph metrics (last l)

let width_of_string ?prev metrics s =
  let w = ref 0. in
  let prev = ref prev in
    iter (fun c -> w := !w +. advance metrics !prev c; prev := glyph metrics c) s;
    !w

(* For now, split each text element into words, and lay them out ragged right
   on one long page. Words longer than a whole line just fall off the margin,
   unless split_long_words is set, in which case such a word is split between
   characters across as many lines as needed. Turn text newlines into real
   newlines. *)
(* Split into words on spaces. Find how many words (at least one, to make
   progress) fit into the available space. We set needs_newline if the next
   word would overflow. Return (text, needs_newline, remaining_text) *)
(* When characters come from several subset fonts, a word may be spread over
   several text elements. The function [continuation], given the last character of
   this text, returns the width of the rest of its last word. *)
let split_text ~split_long_words ~at_line_start ~prev ~continuation space_left metrics t =
  let after_space = match prev with Some (_, 32) -> true | _ -> false in
  let mid_word = prev <> None && not after_space in
  let chars = ref t in
  let words = ref [] in
  let space_left = ref space_left in
  (* The character before the current word, if any, for kerning. *)
  let prev = ref prev in
  let return needs_newline =
    (flatten (rev !words), needs_newline, !chars)
  in
    try
      while !chars <> [] do
        let word, rest = cleavewhile (neq ' ') !chars in
          let w = width_of_string ?prev:!prev metrics word in
          let whole_w = if rest = [] then w +. continuation (last_glyph metrics !prev word) else w in
          if !words = [] && after_space && not at_line_start && whole_w >= !space_left then
            raise Exit
          else if split_long_words && !words = [] && w >= !space_left then
            begin
              (* The first word does not fit. If we are not at the start of a
                 line, or part way through a word, just ask for a new line and
                 try again. Otherwise, take as many characters as fit (at least
                 one, to make progress). *)
              let first_fits = word <> [] && advance metrics !prev (hd word) < !space_left in
              if not at_line_start && not (mid_word && first_fits) then raise Exit;
              let rec take_fitting a w = function
                | c::cs as l ->
                    let prev = match a with [] -> !prev | p::_ -> glyph metrics p in
                    let w = w +. advance metrics prev c in
                      if a = [] || w < !space_left then take_fitting (c::a) w cs else (rev a, l)
                | [] -> (rev a, [])
              in
              let taken, left = take_fitting [] 0. word in
                if left = [] then
                  begin
                    (* The whole word fits after all. *)
                    words := [word];
                    chars := rest;
                    if rest <> [] then chars := tl rest
                  end
                else
                  begin
                    words := [taken];
                    chars := left @ rest
                  end;
                raise Exit
            end
          else if !words = [] || whole_w < !space_left
            then
              let is_last_word = rest = [] in
              let new_word = if is_last_word then word else word @ [' '] in
                begin
                  words := new_word::!words;
                  space_left := !space_left -. width_of_string ?prev:!prev metrics new_word;
                  prev := last_glyph metrics !prev new_word
                end
            else raise Exit;
          chars := if rest = [] then [] else tl rest;
      done;
      return false
    with
      Exit -> return (!chars <> [])

(* Change font. We kern across a change of font, since the characters might be in
   different subsets of one font, but not if the size changes. *)
let change_font s id f fontsize =
  begin match s.metrics with
  | Some {mfontsize} when mfontsize = fontsize -> ()
  | _ -> s.prev <- None
  end;
  s.metrics <- Some (font_metrics id f fontsize)

let layout ~split_long_words lmargin rmargin papersize i =
  let width = Pdfunits.points (Pdfpaper.width papersize) (Pdfpaper.unit papersize) in
  let o = ref [] in
  let s = initial_state () in
  let xpos_max = width -. lmargin in
    s.xpos <- lmargin;
    (* The width of the rest of a word, in the elements following it. *)
    let rec continuation metrics rest prev =
      match rest with
      | Font (id, f, fontsize)::t ->
          let prev = if fontsize = metrics.mfontsize then prev else None in
            continuation (font_metrics id f fontsize) t prev
      | Text text::t ->
          let word, after = cleavewhile (neq ' ') text in
            width_of_string ?prev metrics word
            +. (if after = [] then continuation metrics t (last_glyph metrics prev word) else 0.)
      | _ -> 0.
    in
    let rec layout_element rest = function
    | Font (id, f, fontsize) ->
        change_font s id f fontsize;
        o := Font (id, f, fontsize) :: !o
    | Text text ->
        if text = [] then () else
          begin
            let this_line, needs_newline, remaining_text =
              split_text
                ~split_long_words ~at_line_start:(s.xpos = lmargin) ~prev:s.prev
                ~continuation:(continuation (unopt s.metrics) rest)
                (xpos_max -. s.xpos) (unopt s.metrics) text
            in
              if this_line <> [] then o := Text this_line :: !o;
              s.xpos <- s.xpos +. width_of_string ?prev:s.prev (unopt s.metrics) this_line;
              s.prev <- last_glyph (unopt s.metrics) s.prev this_line;
              if needs_newline then layout_element rest NewLine;
              if remaining_text <> [] then layout_element rest (Text remaining_text)
          end
    | HGlue len as glue ->
        s.xpos <- s.xpos +. len;
        s.prev <- None;
        o := glue :: !o;
        if s.xpos >= xpos_max then layout_element rest NewLine
    | NewLine ->
        s.xpos <- lmargin;
        s.prev <- None;
        o := NewLine :: !o
    | x ->
        o := x :: !o
    in
    let rec layout_elements = function
    | h::t -> layout_element t h; layout_elements t
    | [] -> ()
    in
    layout_elements i;
    rev !o

(* Paginate, simply line-based. When ypos + lineheight exceeds max_ypos, we
   insert a page break. In addition, we re-write any paragraph tag/endtag to
   make sure they appear on both pages. *)
let paginate tmargin bmargin papersize i =
  let height = Pdfunits.points (Pdfpaper.height papersize) (Pdfpaper.unit papersize) in
  let o = ref [] in
  let s = initial_state () in
  s.ypos <- tmargin;
  let max_ypos = height -. bmargin in
  let tag = ref None in
  let rec process = function
   | VGlue len as glue ->
       s.ypos <- s.ypos +. len;
       o := glue :: !o;
       if s.ypos > max_ypos then process NewPage
   | NewLine ->
       s.ypos <- s.ypos +. s.fontsize *. s.linespacing;
       o := NewLine::!o;
       if s.ypos > max_ypos then process NewPage
   | Font (id, f, fs) ->
       s.font <- Some f;
       s.fontid <- Some id;
       s.fontsize <- fs;
       o := Font (id, f, fs)::!o
   | NewPage ->
       s.ypos <- tmargin +. s.fontsize;
       begin match !tag with Some (s, i) -> o := EndTag::!o | None -> () end;
       o := NewPage::!o;
       begin match !tag with Some (s, i) -> o := Tag (s, i)::!o | None -> () end
   | BeginDocument ->
       s.ypos <- tmargin +. s.fontsize;
       o := BeginDocument::!o
   | Tag (s, i) ->
       tag := Some (s, i);
       o := Tag (s, i)::!o
   | EndTag ->
       tag := None;
       o := EndTag::!o
   | Linespacing f ->
       s.linespacing <- f;
       o := Linespacing f::!o
   | Justification j ->
       s.justification <- j;
       o := Justification j::!o
   | x -> o := x::!o
  in
    iter process i;
    rev !o

let make_resources fontobjnums opacities =
  Pdf.Dictionary
    [("/Font", Pdf.Dictionary (map (fun fo -> ("/F" ^ string_of_int fo, Pdf.Indirect fo)) (setify fontobjnums)));
     ("/ExtGState", Pdf.Dictionary (map (fun (n, o) -> (n, (Pdf.Dictionary [("/ca", Pdf.Real o); ("/CA", Pdf.Real o)]))) opacities))]

let make_annotations pdf annots =
  if annots = [] then Pdf.Dictionary [] else
    Pdf.Dictionary ["/Annots", Pdf.Array (map (function a -> Pdf.Indirect (Pdf.addobj pdf a)) annots);
                    "/Tabs", Pdf.Name "/S"]

let number_tags n l =
  let rec number_tags a n = function
    | Tag (s, _)::t -> number_tags (Tag (s, n)::a) (n + 1) t
    | h::t -> number_tags (h::a) n t
    | [] -> rev a
  in
    number_tags [] n l

(* TODO: We calculate the total width between newlines (include doc beginning and
   list end as newlines) by summing widths of text and hglue then add hglue at
   the beginning of the line to do the justification. Full for right-justified
   or half for centred. No change for left justification. *)
let process_justification w i =
  i

(* At this stage, just Font and Text and HGlue 0. and VGlue 0. and Newline and
   NewPage elements. Split on NewPages, typeset each page, add font
   dictionaries. New page only creates a page when that page has content. *)
let typeset ?(split_long_words=false) ~process_struct_tree lmargin rmargin tmargin bmargin papersize pdf i =
  Hashtbl.clear width_table_cache;
  let debug = false in
  if debug then (print_endline "***input:\n\n"; print_endline (to_string i));
  Cpdfutil.progress_line "Layout...";
  let i = number_tags 0 i in
  let i = layout ~split_long_words lmargin rmargin papersize i in
  if debug then (print_endline "***after layout:\n\n"; print_endline (to_string i));
  Cpdfutil.progress_line "Paginate...";
  let i = paginate tmargin bmargin papersize i in
  if debug then (print_endline "***after pagination:\n\n"; print_endline (to_string i));
  let width = Pdfunits.points (Pdfpaper.width papersize) (Pdfpaper.unit papersize) in
  let i = process_justification (width -. lmargin -. rmargin) i in
  let height = Pdfunits.points (Pdfpaper.height papersize) (Pdfpaper.unit papersize) in
  let s = initial_state () in
  s.xpos <- lmargin;
  s.ypos <- tmargin;
  let mcidr = ref ~-1 in
  let mcid () = incr mcidr; !mcidr in
  let ops = ref [] in
  let fonts = ref [] in
  let thispagefontnums = ref [] in
  let thispageextgstate = ref [] in
  let thispageannotations = ref [] in
  let thisdestrectangles = ref [] in
  let pages = ref [] in
  let tags = ref [] in
  let tagsout = ref [] in
  let write_page () =
    let ops = if process_struct_tree then add_artifacts (rev !ops) else rev !ops in
    let page =
      {Pdfpage.content = if ops = [] then [] else [Pdfops.stream_of_ops ops];
       Pdfpage.mediabox = Pdfpage.rectangle_of_paper papersize;
       Pdfpage.resources = make_resources !thispagefontnums !thispageextgstate;
       Pdfpage.rotate = Pdfpage.Rotate0;
       Pdfpage.rest = make_annotations pdf !thispageannotations}
    in
      pages := page::!pages;
      tagsout := rev !tags::!tagsout;
      tags := []
  in
  let rec typeset_element = function
    | Text [] -> ()
    | Text cps ->
        let metrics = unopt s.metrics in
        s.xpos <- s.xpos +. kern metrics s.prev (hd cps);
        ops :=
          Pdfops.Op_Q
          ::Pdfops.Op_ET
          ::Cpdfembed.show_text (unopt s.font) (implode cps)
          ::Pdfops.Op_BT
          ::Pdfops.Op_cm (Pdftransform.mktranslate s.xpos (height -. s.ypos))
          ::Pdfops.Op_q
          ::!ops;
        (* If a destination, add the rectangle to the pile of rectangles for this annotation. *)
        if s.dest <> None then
          begin
            let minx, miny = s.xpos, height -. s.ypos in
              thisdestrectangles := (minx, miny, minx +. width_of_string metrics cps, miny +. s.fontsize)::!thisdestrectangles
          end;
        s.xpos <- s.xpos +. width_of_string metrics cps;
        s.prev <- last_glyph metrics s.prev cps
    | Font (id, f, fontsize) ->
        let name, objnum =
          match List.assoc_opt id !fonts with
          | Some objnum -> ("/F" ^ string_of_int objnum, objnum)
          | None ->
              let num = Pdftext.write_font pdf f in
              let n = "/F" ^ string_of_int num in
                fonts := (id, num) :: !fonts;
                (n, num)
        in
          change_font s id f fontsize;
          s.font <- Some f;
          s.fontid <- Some id;
          s.fontsize <- fontsize;
          thispagefontnums := objnum :: !thispagefontnums;
          ops := Pdfops.Op_Tf (name, fontsize)::!ops
    | HGlue len ->
        s.xpos <- s.xpos +. len;
        s.prev <- None
    | VGlue len ->
        s.ypos <- s.ypos +. len
    | NewLine ->
        s.xpos <- lmargin;
        s.prev <- None;
        typeset_element (VGlue (s.fontsize *. s.linespacing))
    | NewPage ->
        write_page ();
        thispagefontnums := [];
        thispageannotations := [];
        thispageextgstate := [];
        ops := [];
        mcidr := -1;
        if s.font <> None && s.fontid <> None then typeset_element (Font (unopt s.fontid, unopt s.font, s.fontsize));
        s.xpos <- lmargin;
        s.prev <- None;
        s.ypos <- tmargin +. s.fontsize;
        typeset_element (Colour s.colour);
        typeset_element (Outline s.outline);
        typeset_element (Opacity s.opacity);
        typeset_element (Linewidth s.linewidth);
    | BeginDocument ->
        s.ypos <- tmargin +. s.fontsize
    | BeginDest (dest, contents) ->
        s.dest <- Some (dest, contents)
    | EndDest ->
        if !thisdestrectangles <> [] && s.dest <> None then
          let annot (minx, miny, maxx, maxy) =
            let dest, contents = unopt s.dest in
            Pdf.Dictionary
              ((match contents with None -> [] | Some s -> [("/Contents", Pdf.String s)])
               @
              [("/Type", Pdf.Name "/Annot");
               ("/Subtype", Pdf.Name "/Link");
               ("/Border", Pdf.Array [Pdf.Real 0.; Pdf.Real 0.; Pdf.Real 0.]);
               ("/Rect", Pdf.Array [Pdf.Real minx; Pdf.Real miny; Pdf.Real maxx; Pdf.Real maxy]);
               ("/Dest", Pdfdest.pdfobject_of_destination dest)])
          in
            thispageannotations := map annot !thisdestrectangles @ !thispageannotations;
        s.dest <- None;
        thisdestrectangles := []
   | Tag (s, i) ->
       tags := (s, i)::!tags;
       ops := Pdfops.Op_BDC ("/" ^ s, Pdf.Dictionary [("/MCID", Pdf.Integer (mcid ()))])::!ops
   | EndTag -> ops := Pdfops.Op_EMC::!ops
   | Outline b -> s.outline <- b; ops := Pdfops.Op_Tr (if b then 1 else 0)::!ops
   | Colour c -> s.colour <- c; ops := Cpdfutil.colour_op c::Cpdfutil.colour_op_stroke c::!ops
   | Opacity f ->
       s.opacity <- f;
       if f < 1.0 then
        begin
          let name = "/gs" ^ string_of_int (length !thispageextgstate) in
            thispageextgstate := (name, f)::!thispageextgstate;
            ops := Pdfops.Op_gs name::!ops
        end
   | Linewidth f -> s.linewidth <- f; ops := Pdfops.Op_w f::!ops
   | Linespacing f -> s.linespacing <- f
   | Justification j -> s.justification <- j
  in
    Cpdfutil.progress_line "Typeset...";
    iter typeset_element i;
    write_page ();
    (rev !pages, rev !tagsout)
