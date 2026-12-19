(* Processing page content. *)
open Pdfutil

type fpoint = float * float

type winding_rule = EvenOdd | NonZero

type segment =
  | Straight of fpoint * fpoint
  | Bezier of fpoint * fpoint * fpoint * fpoint

type hole = Hole | Not_hole

type closure = Closed | Open

type subpath = hole * closure * segment list

type path = winding_rule * subpath list

type drawn_path =
  {stroked : bool;
   filled : bool;
   path : path}

type partial =
  | NoPartial
  | PartialPath of fpoint * fpoint * segment list * subpath list 

type tiling = {tiling_objnum : int}

type function_shading =
  {funshading_domain : float * float * float * float;
   funshading_matrix : Pdftransform.transform_matrix;
   funshading_function : Pdffun.t}

type radial_shading =
  {radialshading_coords : float * float * float * float * float * float;
   radialshading_domain : float * float;
   radialshading_function : Pdffun.t list;
   radialshading_extend : bool * bool}

type axial_shading =
  {axialshading_coords : float * float * float * float;
   axialshading_domain : float * float;
   axialshading_function : Pdffun.t list;
   axialshading_extend : bool * bool}

type shading_kind =
 | FunctionShading of function_shading
 | AxialShading of axial_shading
 | RadialShading of radial_shading
 | FreeFormGouraudShading
 | LatticeFormGouraudShading
 | CoonsPatchMesh
 | TensorProductPatchMesh

type shading =
 {shading_colourspace : Pdf.pdfobject;
  shading_background : Pdf.pdfobject option;
  shading_bbox : Pdf.pdfobject option;
  shading_antialias : bool;
  shading_matrix : Pdftransform.transform_matrix;
  shading_extgstate : Pdf.pdfobject;
  shading : shading_kind}

type pattern =
  | ColouredTilingPattern of tiling
  | UncolouredTilingPattern of tiling
  | ShadingPattern of shading

type colvals =
  | Floats of float list
  | Named of (string * float list)
  | Pattern of pattern

type font_data =
  {mutable fontobj : Pdftext.font;
   mutable extra_metrics : float * float;
   mutable table : (int, string) Hashtbl.t;
   mutable text_extractor : Pdftext.text_extractor option;
   mutable codespace : (string * string) list; (** CMap codespace ranges (low, high) for a CIDKeyed font. Empty for simple fonts. *)
   mutable cidmap : (int * int * int * int) array list} (** Code-to-CID ranges (code length in bytes, low, high, first CID), in priority order, each array sorted. Empty means the identity mapping. *)

type text_state =
  {mutable character_spacing : float;
   mutable word_spacing : float;
   mutable horizontal_scaling : float;
   mutable leading : float;
   mutable font : string;
   mutable font_data : font_data;
   mutable font_cache : (string, font_data) Hashtbl.t;
   mutable font_size : float;
   mutable rendering_mode : int;
   mutable rise : float;
   mutable knockout : bool;
   mutable t_m : Pdftransform.transform_matrix;
   mutable t_lm : Pdftransform.transform_matrix}

type mode =
  | Graphics
  | Text

type state =
  {mutable mode : mode;
   mutable ctm : Pdftransform.transform_matrix;
   mutable pattern_base : Pdftransform.transform_matrix; (* Pattern space for patterns used here: the page's, or the form's. *)
   mutable partial_path : partial;
   mutable path : drawn_path;
   mutable clipping_path : path list;
   mutable colourspace_stroke : Pdfspace.t;
   mutable colourspace_non_stroke : Pdfspace.t;
   mutable colour_stroke : colvals;
   mutable colour_non_stroke : colvals;
   mutable text_state : text_state;
   mutable line_width : float;
   mutable line_cap : int;
   mutable line_join : int;
   mutable miter_limit : float;
   mutable dash_pattern : float list * float;
   mutable rendering_intent : string;
   mutable stroke_adjustment : bool;
   mutable blend_mode : Pdf.pdfobject;
   mutable soft_mask : Pdf.pdfobject;
   mutable soft_mask_ctm : Pdftransform.transform_matrix; (* The CTM when the soft mask was set. *)
   mutable alpha_constant_stroke : float;
   mutable alpha_constant_non_stroke : float;
   mutable alpha_source : bool;
   mutable black_point_compensation : string;
   mutable overprint_stroke : bool;
   mutable overprint_non_stroke : bool;
   mutable overprint_mode : int;
   mutable black_generation : Pdf.pdfobject;
   mutable undercolour_removal : Pdf.pdfobject;
   mutable transfer : Pdf.pdfobject;
   mutable halftone : Pdf.pdfobject;
   mutable halftone_origin : Pdf.pdfobject;
   mutable flatness : float;
   mutable smoothness : float;
   mutable d0 : (float * float) option;
   mutable d1 : (float * float * float * float * float * float) option;
   mutable marked_content_point : (string * Pdf.pdfobject option) option;
   mutable marked_content : (string * Pdf.pdfobject option) list}

type bounding_box =
  Quad of float * float * float * float * float * float * float * float

type content =
  | Glyph of int
  | InlineImage of Pdf.pdfobject * Pdfio.bytes
  | Image of string * bool * (float * float * float * float) option ref (* query chop? *)
  | Path of drawn_path
  | Shading of string
  | Clip (* This is just for -show-bboxes. Clipping exists in the state otherwise. *)

type t =
  {bounding_box : bounding_box;
   content : content;
   state : state}

type helpers =
  {path_to_jbig2dec : string;
   path_to_convert : string;
   path_to_jbig2enc : string;
   color : Cpdfutil.colour;
   process_patterns : bool}

let empty_helpers =
  {path_to_jbig2dec = "";
   path_to_convert = "";
   path_to_jbig2enc = "";
   color = Cpdfutil.Grey 0.;
   process_patterns = false}

let initial_text_state () =
  {character_spacing = 0.;
   word_spacing = 0.;
   horizontal_scaling = 1.;
   leading = 0.;
   font = "";
   font_data =
     {fontobj = Pdftext.StandardFont (Pdftext.TimesRoman, Pdftext.WinAnsiEncoding);
      extra_metrics = (0., 0.);
      table = null_hash ();
      text_extractor = Some (Pdftext.text_extractor_of_font_real (Pdftext.StandardFont (Pdftext.TimesRoman, Pdftext.WinAnsiEncoding)));
      codespace = [];
      cidmap = []};
   font_cache = null_hash ();
   font_size = 12.;
   rendering_mode = 0;
   rise = 0.;
   knockout = true;
   t_m = Pdftransform.i_matrix;
   t_lm = Pdftransform.i_matrix}

let initial_state (minx, miny, maxx, maxy) =
  {mode = Graphics;
   ctm = Pdftransform.i_matrix;
   pattern_base = Pdftransform.i_matrix;
   clipping_path =
     [(EvenOdd, [(Not_hole, Closed,
                 [Straight ((minx, miny), (minx, maxy));
                  Straight ((minx, maxy), (maxx, maxy));
                  Straight ((maxx, maxy), (maxx, miny));
                  Straight ((maxx, miny), (minx, miny))])])];
   partial_path = NoPartial;
   path = {filled = false; stroked = false; path = (EvenOdd, [])};
   colourspace_stroke = Pdfspace.DeviceGray;
   colourspace_non_stroke = Pdfspace.DeviceGray;
   colour_non_stroke = Floats [0.];
   colour_stroke = Floats [0.];
   text_state = initial_text_state ();
   line_width = 1.;
   line_cap = 0;
   line_join = 0;
   miter_limit = 10.;
   dash_pattern = ([], 0.);
   rendering_intent = "/RelativeColorimetric";
   stroke_adjustment = false;
   blend_mode = Pdf.Name "/Normal";
   soft_mask = Pdf.Name "/None";
   soft_mask_ctm = Pdftransform.i_matrix;
   alpha_constant_stroke = 1.;
   alpha_constant_non_stroke = 1.;
   alpha_source = false;
   black_point_compensation = "/Default";
   overprint_stroke = false;
   overprint_non_stroke = false;
   overprint_mode = 0;
   black_generation = Pdf.Null;
   undercolour_removal = Pdf.Null;
   transfer = Pdf.Null;
   halftone = Pdf.Null;
   halftone_origin = Pdf.Null;
   flatness = 1.;
   smoothness = 0.5;
   d0 = None;
   d1 = None;
   marked_content_point = None;
   marked_content = []}

(* A state for content whose starting state is not known: a Form XObject, which
   inherits the state where it is drawn, or a Type3 glyph procedure. Each
   parameter has a value which no operator can set, so the first setting of each
   is never thought redundant. The values are finite, so that operators relative
   to them (T* with an unknown leading, for example) still change the state.
   Booleans cannot be given such a value: see [compress]. The CTM need not be
   unknown, since cm composes onto it. The path is not inherited. *)
let unknown_value = ~-.1.23456789e-299

let unknown_state mediabox =
  let s = initial_state mediabox in
  let unknown_space = Pdfspace.CalGray ((-1., -1., -1.), (-1., -1., -1.), unknown_value) in
  let unknown_colour = Named ("", []) in
  let unknown_object = Pdf.Name "" in
    {s with
       colourspace_stroke = unknown_space;
       colourspace_non_stroke = unknown_space;
       colour_stroke = unknown_colour;
       colour_non_stroke = unknown_colour;
       text_state =
         {s.text_state with
            character_spacing = unknown_value;
            word_spacing = unknown_value;
            horizontal_scaling = unknown_value;
            leading = unknown_value;
            font = "";
            font_size = unknown_value;
            rendering_mode = min_int;
            rise = unknown_value};
       line_width = unknown_value;
       line_cap = min_int;
       line_join = min_int;
       miter_limit = unknown_value;
       dash_pattern = ([unknown_value], unknown_value);
       rendering_intent = "";
       blend_mode = unknown_object;
       soft_mask = unknown_object;
       alpha_constant_stroke = unknown_value;
       alpha_constant_non_stroke = unknown_value;
       black_point_compensation = "";
       overprint_mode = min_int;
       black_generation = unknown_object;
       undercolour_removal = unknown_object;
       transfer = unknown_object;
       halftone = unknown_object;
       halftone_origin = unknown_object;
       flatness = unknown_value;
       smoothness = unknown_value}

(* Compare two states. The font data and font cache are left out: they are
   determined by the font name, which is compared, and they contain closures,
   which [compare] cannot handle. *)
let compare_font_data =
  {fontobj = Pdftext.StandardFont (Pdftext.TimesRoman, Pdftext.WinAnsiEncoding);
   extra_metrics = (0., 0.);
   table = null_hash ();
   text_extractor = None;
   codespace = [];
   cidmap = []}

let compare_font_cache = null_hash ()

(* The fields are blanked in place and restored, rather than copied, since this
   is called for every operator by [compress]. *)
let compare_state a b =
  let fa = a.text_state.font_data and ca = a.text_state.font_cache in
  let fb = b.text_state.font_data and cb = b.text_state.font_cache in
  let restore () =
    a.text_state.font_data <- fa; a.text_state.font_cache <- ca;
    b.text_state.font_data <- fb; b.text_state.font_cache <- cb
  in
    a.text_state.font_data <- compare_font_data; a.text_state.font_cache <- compare_font_cache;
    b.text_state.font_data <- compare_font_data; b.text_state.font_cache <- compare_font_cache;
    match compare a b with
    | r -> restore (); r
    | exception e -> restore (); raise e

let copystate state =
  let text_state = {state.text_state with leading = state.text_state.leading} in
    {state with text_state}

let push_statestack statestack state =
  statestack =| copystate state

let pop_statestack statestack state =
  match !statestack with
  | [] -> Pdfe.log "Warning: Unbalanced q/Q Ops"
  | h::t ->
      (* The current path is not part of the graphics state, so Q does not restore it. *)
      let partial_path = !state.partial_path in
        statestack := t;
        state := h;
        !state.partial_path <- partial_path

(* Calculate the bounding box (xmin, xmax, ymin, ymax) of a path. *)
let bbox_of_segment = function
  | Straight ((x1, y1), (x2, y2)) ->
      fmin x1 x2, fmax x1 x2, fmin y1 y2, fmax y1 y2
  | Bezier ((x1, y1), (x2, y2), (x3, y3), (x4, y4)) ->
      fmin (fmin x1 x2) (fmin x3 x4), fmax (fmax x1 x2) (fmax x3 x4),
      fmin (fmin y1 y2) (fmin y3 y4), fmax (fmax y1 y2) (fmax y3 y4)

let bbox_of_path (_, subpaths) =
  let segments =
    flatten (map (function (_, _, l) -> l) subpaths)
  in
    fold_left
      box_union_float
      (max_float, ~-. max_float, max_float, ~-. max_float)
      (map bbox_of_segment segments)

(* Eventually this will be replaced with one operating on Pdfspace.t, of course. *)
let rec initial_colour pdf resources = function
  | Pdf.Name "/DeviceGray"
  | Pdf.Array (Pdf.Name "/CalGray"::_) ->
      Floats [0.]
  | Pdf.Name "/DeviceRGB"
  | Pdf.Array (Pdf.Name "/CalRGB"::_) ->
      Floats [0.; 0.; 0.]
  | Pdf.Name "/DeviceCMYK" ->
      Floats [0.; 0.; 0.; 1.]
  | Pdf.Name "/Pattern"
  | Pdf.Array [Pdf.Name "/Pattern"] ->
      Floats [0.]
  | Pdf.Array elts as cs ->
      (* ISO 32000 8.6: ICCBased and Lab start with every component 0, moved
         into /Range if need be. Separation and DeviceN start with every
         component 1. Indexed starts at 0. *)
      let zeros_in_range n range =
        let range = match range with Some (Pdf.Array r) -> (try map (Pdf.getnum pdf) r with _ -> []) | _ -> [] in
          map
            (fun i ->
               match (try drop range (i * 2) with Invalid_argument _ -> []) with
               | lo::hi::_ -> fmin hi (fmax lo 0.)
               | _ -> 0.)
            (ilist 0 (n - 1))
      in
      begin match elts with
        | [Pdf.Name "/ICCBased"; iccstream] ->
            let iccstream = Pdf.direct pdf iccstream in
            let n =
              match Pdf.lookup_direct pdf "/N" iccstream with
              | Some (Pdf.Integer n) when n > 0 -> n
              | _ ->
                  match Pdf.lookup_direct pdf "/Alternate" iccstream with
                  | Some space -> length (match initial_colour pdf resources space with Floats l -> l | _ -> [0.])
                  | None -> Pdfe.log "Bad ICCBased colourspace\n"; 1
            in
              Floats (zeros_in_range n (Pdf.lookup_direct pdf "/Range" iccstream))
        | [Pdf.Name "/Lab"; dict] ->
            let range =
              match Pdf.lookup_direct pdf "/Range" (Pdf.direct pdf dict) with
              | Some (Pdf.Array r) -> Some (Pdf.Array (Pdf.Real 0.::Pdf.Real 100.::r))
              | _ -> None
            in
              Floats (zeros_in_range 3 range)
        | Pdf.Name "/Lab"::_ -> Floats [0.; 0.; 0.]
        | Pdf.Name ("/Indexed" | "/I")::_ -> Floats [0.]
        | [Pdf.Name "/Separation"; _; _; _] -> Floats [1.]
        | Pdf.Name "/DeviceN"::names::_ ->
            begin match Pdf.direct pdf names with
            | Pdf.Array names -> Floats (many 1. (length names))
            | _ -> Floats [1.]
            end
        | [Pdf.Name "/Pattern"; alternate] ->
            initial_colour pdf resources alternate
        | _ -> Pdfe.log (Printf.sprintf "%s\n" (Pdfwrite.string_of_pdf cs)); Floats [0.]
      end
  | Pdf.Indirect _ as indirect ->
      initial_colour pdf resources (Pdf.direct pdf indirect)
  | Pdf.Name n ->
      begin match Pdf.lookup_chain pdf resources ["/ColorSpace"; n] with
      | Some cs -> initial_colour pdf resources cs
      | None -> Pdfe.logf "Can't find colourspace %s\n" n; Floats [0.]
      end
  | p ->
      Pdfe.logf "Unknown colourspace %s" (Pdfwrite.string_of_pdf p);
      Floats [0.]

(* The predefined vertical CMaps of ISO 32000 (Table 118) are exactly those
   whose names end in -V, together with V itself. *)
let vertical = function
  | Pdftext.CIDKeyedFont (_, _, Pdftext.Predefined n) ->
      let l = String.length n in
        n = "/V" || (l >= 2 && String.sub n (l - 2) 2 = "-V")
  | Pdftext.CIDKeyedFont (_, _, Pdftext.CMap {wmode}) -> wmode = 1
  | _ ->
      false

(* Glyph metrics in glyph space: (advance, horizontal width, position vector
   x, position vector y). The advance is along the writing direction. For a
   vertical font, it is the vertical displacement w1y (normally negative), the
   horizontal width w0 is used for the glyph's bounding box, and the glyph is
   drawn with its horizontal-mode origin displaced from the current point by
   minus the position vector (ISO 32000 9.7.4.3). For other fonts, the advance
   and horizontal width are the same, and the position vector is zero. For a
   CIDKeyed font, [charcode] is the CID. *)
let width_of_charcode font charcode table =
  match font with
  | Pdftext.SimpleFont {Pdftext.fontmetrics = Some fontmetrics} ->
      let matrix =
        match font with
        | Pdftext.SimpleFont {Pdftext.fonttype = Pdftext.Type3 {fontmatrix}} -> fontmatrix
        | _ -> Pdftransform.i_matrix
      in
      begin try let w = fst (Pdftransform.transform_matrix matrix (fontmetrics.(charcode), 0.)) in (w, w, 0., 0.) with
        e ->
          Pdfe.log (Printf.sprintf "Unable to get width (%s, %s, %i)\n" (Printexc.to_string e) (Pdftext.string_of_font font) charcode);
          (0., 0., 0., 0.)
      end
  | Pdftext.StandardFont (f, encoding) ->
      begin try let w = float_of_int (Pdfstandard14.charwidth encoding table f charcode) in (w, w, 0., 0.) with
        e ->
          Pdfe.log (Printf.sprintf "Unable to get width - StandardFont (%s, %s, %i)\n" (Printexc.to_string e) (Pdftext.string_of_font font) charcode);
          (0., 0., 0., 0.)
      end
  | Pdftext.CIDKeyedFont (_, {cid_widths; cid_widths2; cid_default_width; cid_default_width2}, _) ->
      let w0 =
        match Hashtbl.find_opt cid_widths charcode with
        | Some f -> f
        | None -> cid_default_width
      in
        if vertical font then
          match Hashtbl.find_opt cid_widths2 charcode with
          | Some (w1y, vx, vy) -> (w1y, w0, vx, vy)
          | None ->
              (* /DW2 [vy w1y], with default position vector x of half the horizontal width. *)
              let vy, w1y = cid_default_width2 in
                (w1y, w0, w0 /. 2., vy)
        else
          (w0, w0, 0., 0.)
  | _ ->
    Pdfe.log (Printf.sprintf "Unable to get width for font (%s, %i)\n" (Pdftext.string_of_font font) charcode);
    (0., 0., 0., 0.)

let extract_num header s =
  match Pdfgenlex.lex_string (Hashtbl.find header s) with
  | [Pdfgenlex.LexInt i] -> Pdf.Integer i
  | [Pdfgenlex.LexReal f] -> Pdf.Real f
  | _ ->
      Pdfe.logf "extract_num: %s\n" s;
      Pdf.Integer 0

let extract_rectangle header s =
  match Pdfgenlex.lex_string (Hashtbl.find header s) with
  | [Pdfgenlex.LexInt _; LexInt y0; LexInt _; LexInt y1] -> (Pdf.Integer (min y0 y1), Pdf.Integer (max y0 y1))
  | _ ->
      Pdfe.logf "extract_rectangle: %s\n" s;
      (Pdf.Integer 0, Pdf.Integer 0)

let extra_metrics = function
  | Pdftext.SimpleFont {fonttype = Pdftext.Type3 {fontmatrix; fontbbox = (minx, miny, maxx, maxy)}} ->
      (snd (Pdftransform.transform_matrix fontmatrix (0., maxy)),
       snd (Pdftransform.transform_matrix fontmatrix (0., miny)))
  | Pdftext.SimpleFont {fontdescriptor = Some {ascent; descent; fontbbox}}
  | Pdftext.CIDKeyedFont (_, {cid_fontdescriptor = {ascent; descent; fontbbox}}, _) ->
      begin match fontbbox with
      | (0., 0., 0., 0.) -> (ascent, descent)
      | (_, miny, _, maxy) -> (maxy, miny)
      end
  | Pdftext.StandardFont (font, _) ->
      let header, _, _, _ = Pdfstandard14.afm_data font in
        let ascender, descender = try extract_rectangle header "FontBBox" with _ -> Pdf.Integer 0, Pdf.Integer 0 in
        let ascender, descender =
          if ascender = Pdf.Integer 0 && descender = Pdf.Integer 0 then
            (begin try extract_num header "Ascender" with _ -> Pdf.Integer 0 end,
            begin try extract_num header "Descender" with _ -> Pdf.Integer 0 end)
          else
            (ascender, descender)
        in
          begin match ascender with Pdf.Integer i -> float_of_int i | Pdf.Real r -> r | _ -> 0. end,
          begin match descender with Pdf.Integer i -> float_of_int i | Pdf.Real r -> r | _ -> 0. end
  | Pdftext.SimpleFont _ ->
      Pdfe.log "Missing fontdescriptor in SimpleFont";
      (0., 0.)

(* Decoding strings in CIDKeyed fonts (ISO 32000 9.7.6.2). A string is split
   into codes of one to four bytes using the codespace ranges of the font's
   CMap, and each code is mapped to a CID, by which the glyph's width is looked
   up. The predefined CMaps are in Cpdfcmapdata. Codespace ranges are pairs of
   byte strings of equal length. Code-to-CID mappings are a list, in priority
   order, of arrays of ranges (code length in bytes, low code, high code, first
   CID), sorted for binary search. An empty list means the identity mapping.
   A notdef range, which maps all its codes to the one CID c, is stored with
   first CID -c - 1, in tables of lower priority than all ordinary ones. *)
type cidmap = (int * int * int * int) array list

let range lo hi =
  let bytes_of_hex h = implode (map (fun p -> char_of_int (int_of_string ("0x" ^ implode p))) (splitinto 2 (explode h))) in
    (bytes_of_hex lo, bytes_of_hex hi)

let two_byte = [range "0000" "FFFF"]

(* Tokens of a CMap: hex strings, integers and names / keywords. Anything else
   is skipped. *)
type cmap_token = CMapHex of string | CMapInt of int | CMapWord of string

let lex_cmap s =
  let n = String.length s in
  let toks = ref [] in
  let i = ref 0 in
    while !i < n do
      match s.[!i] with
      | '<' when !i + 1 < n && s.[!i + 1] = '<' -> i := !i + 2
      | '<' ->
          let j = try String.index_from s !i '>' with Not_found -> n in
          let hex = implode (keep (function '0'..'9' | 'a'..'f' | 'A'..'F' -> true | _ -> false) (explode (String.sub s (!i + 1) (max 0 (j - !i - 1))))) in
          let hex = if odd (String.length hex) then hex ^ "0" else hex in
            toks =| CMapHex (implode (map (fun p -> char_of_int (int_of_string ("0x" ^ implode p))) (splitinto 2 (explode hex))));
            i := j + 1
      | '%' -> while !i < n && s.[!i] <> '\n' && s.[!i] <> '\r' do incr i done
      | '/' ->
          (* A name: keep the slash, so we can find "/Name usecmap". *)
          let j = ref (!i + 1) in
            while !j < n && not (Pdf.is_whitespace s.[!j] || Pdf.is_delimiter s.[!j]) do incr j done;
            toks =| CMapWord (String.sub s !i (!j - !i));
            i := !j
      | c when Pdf.is_whitespace c || Pdf.is_delimiter c -> incr i
      | _ ->
          let j = ref !i in
            while !j < n && not (Pdf.is_whitespace s.[!j] || Pdf.is_delimiter s.[!j]) do incr j done;
            let w = String.sub s !i (!j - !i) in
              toks =| (match int_of_string_opt w with Some x -> CMapInt x | None -> CMapWord w);
              i := !j
    done;
    rev !toks

let int_of_code s = fold_left (fun a c -> a * 256 + int_of_char c) 0 (explode s)

let sorted_cidmap l =
  let a = Array.of_list l in
    Array.sort (fun (n, lo, _, _) (n', lo', _, _) -> compare (n, lo) (n', lo')) a;
    a

(* Parse CMap text, giving its own codespace ranges and code-to-CID ranges, and
   the name of any CMap it uses, from "/Name usecmap". *)
let parse_cmap_text data =
  let codespace = ref [] and cidmap = ref [] and notdefmap = ref [] and usecmap = ref None in
  let rec scan = function
    | CMapWord "begincodespacerange"::t -> codespace_entries t
    | CMapWord "begincidrange"::t -> cidrange_entries t
    | CMapWord "begincidchar"::t -> cidchar_entries t
    | CMapWord "beginnotdefrange"::t -> notdefrange_entries t
    | CMapWord "beginnotdefchar"::t -> notdefchar_entries t
    | CMapWord n::CMapWord "usecmap"::t when String.length n > 1 && n.[0] = '/' ->
        usecmap := Some (String.sub n 1 (String.length n - 1)); scan t
    | _::t -> scan t
    | [] -> ()
  and codespace_entries = function
    | CMapHex lo::CMapHex hi::t when String.length lo = String.length hi && lo <> "" ->
        codespace =| (lo, hi); codespace_entries t
    | t -> scan t
  and cidrange_entries = function
    | CMapHex lo::CMapHex hi::CMapInt cid::t ->
        cidmap =| (String.length lo, int_of_code lo, int_of_code hi, cid); cidrange_entries t
    | t -> scan t
  and cidchar_entries = function
    | CMapHex c::CMapInt cid::t ->
        let n = int_of_code c in cidmap =| (String.length c, n, n, cid); cidchar_entries t
    | t -> scan t
  and notdefrange_entries = function
    | CMapHex lo::CMapHex hi::CMapInt cid::t ->
        notdefmap =| (String.length lo, int_of_code lo, int_of_code hi, ~-cid - 1); notdefrange_entries t
    | t -> scan t
  and notdefchar_entries = function
    | CMapHex c::CMapInt cid::t ->
        let n = int_of_code c in notdefmap =| (String.length c, n, n, ~-cid - 1); notdefchar_entries t
    | t -> scan t
  in
    scan (lex_cmap data);
    (rev !codespace, rev !cidmap, rev !notdefmap, !usecmap)

(* Combine a CMap's own data with that of the CMap it uses, giving codespace
   ranges, and the code-to-CID tables in priority order: ordinary mappings
   before notdef mappings, the CMap's own before the used CMap's. *)
let table l = if l = [] then [] else [sorted_cidmap l]

let combine_cmaps (codespace, cidmap, notdefmap) (used_codespace, used_cidmap, used_notdefmap) =
  let codespace = codespace @ used_codespace in
    ((if codespace = [] then two_byte else codespace), table cidmap @ used_cidmap, table notdefmap @ used_notdefmap)

(* A predefined CMap, by name without the leading slash. Parsed once. If we
   don't have it (e.g Identity-H), it is two-byte with the identity mapping. *)
let predefined_cmaps = Hashtbl.create 16

let rec predefined_cmap seen name =
  match Hashtbl.find_opt predefined_cmaps name with
  | Some x -> x
  | None ->
      let r =
        match Cpdfcmapdata.find name with
        | Some data when not (mem name seen) ->
            let codespace, cidmap, notdefmap, usecmap = parse_cmap_text data in
            let used =
              match usecmap with
              | Some n -> predefined_cmap (name::seen) n
              | None -> ([], [], [])
            in
              combine_cmaps (codespace, cidmap, notdefmap) used
        | _ -> (two_byte, [], [])
      in
        Hashtbl.replace predefined_cmaps name r;
        r

(* An embedded CMap. If it uses another CMap, by /UseCMap or "usecmap", that
   one's codespace ranges and mappings are included, at lower priority. *)
let rec embedded_cmap pdf seen cmap =
  let data =
    try
      Pdf.getstream cmap;
      Pdfcodec.decode_pdfstream pdf cmap;
      match cmap with Pdf.Stream {contents = (_, Pdf.Got b)} -> Pdfio.string_of_bytes b | _ -> ""
    with _ -> ""
  in
  let codespace, cidmap, notdefmap, usecmap = parse_cmap_text data in
  let used =
    match Pdf.lookup_direct pdf "/UseCMap" cmap, usecmap with
    | Some (Pdf.Name n), _ when String.length n > 1 -> predefined_cmap [] (String.sub n 1 (String.length n - 1))
    | Some (Pdf.Stream _ as s), _ when not (mem s seen) -> embedded_cmap pdf (s::seen) s
    | _, Some n -> predefined_cmap [] n
    | _ -> ([], [], [])
  in
    combine_cmaps (codespace, cidmap, notdefmap) used

(* Codespace and code-to-CID mapping for a font. Codespace ranges are sorted
   shortest first, for [code_length]. *)
let codespace_of_font pdf fontdict = function
  | Pdftext.CIDKeyedFont _ ->
      let codespace, cidmap, notdefmap =
        match Pdf.lookup_direct pdf "/Encoding" fontdict with
        | Some (Pdf.Name n) when String.length n > 1 -> predefined_cmap [] (String.sub n 1 (String.length n - 1))
        | Some (Pdf.Stream _ as s) -> embedded_cmap pdf [] s
        | _ -> (two_byte, [], [])
      in
        (List.stable_sort (fun (a, _) (b, _) -> compare (String.length a) (String.length b)) codespace, cidmap @ notdefmap)
  | _ -> ([], [])

let make_font_data pdf fontdict fontobj =
  let codespace, cidmap = codespace_of_font pdf fontdict fontobj in
    {fontobj;
     extra_metrics = extra_metrics fontobj;
     table =
       begin match fontobj with
       | Pdftext.StandardFont (_, encoding) -> Pdftext.table_of_encoding encoding
       | _ -> null_hash ()
       end;
     text_extractor = Some (Pdftext.text_extractor_of_font_real fontobj);
     codespace;
     cidmap}

(* The length of the code at position [pos] in [s]. A full match against a
   codespace range is preferred, shortest first. Failing that, we use the
   length of a range whose first byte matches, or the shortest range. *)
let code_length codespace s pos =
  let remaining = String.length s - pos in
  let full_match (lo, hi) =
    let n = String.length lo in
      n <= remaining &&
        let rec check i = i >= n || (s.[pos + i] >= lo.[i] && s.[pos + i] <= hi.[i] && check (i + 1)) in check 0
  in
    match List.find_opt full_match codespace with
    | Some (lo, _) -> String.length lo
    | None ->
        match List.find_opt (fun (lo, hi) -> s.[pos] >= lo.[0] && s.[pos] <= hi.[0]) codespace with
        | Some (lo, _) -> min remaining (String.length lo)
        | None -> min remaining (match codespace with (lo, _)::_ -> String.length lo | [] -> 1)

(* Split a string into its codes, each with its bytes. For simple fonts, every
   code is one byte. *)
let codes_of_string font_data s =
  if font_data.codespace = [] then
    map (fun c -> (int_of_char c, String.make 1 c)) (explode s)
  else
    let rec split pos =
      if pos >= String.length s then [] else
        let n = code_length font_data.codespace s pos in
        let b = String.sub s pos n in
          (int_of_code b, b)::split (pos + n)
    in
      split 0

(* Find the range containing a code of the given length, by binary search. *)
let find_cid_range (a : (int * int * int * int) array) nbytes code =
  let rec search lo hi =
    (* Invariant: the answer, if any, is in a.(lo .. hi - 1). *)
    if lo >= hi then None else
      let mid = (lo + hi) / 2 in
      let (n, l, h, cid) = a.(mid) in
        if (nbytes, code) < (n, l) then search lo mid
        else if n = nbytes && code <= h then Some (if cid < 0 then ~-cid - 1 else cid + code - l)
        else search (mid + 1) hi
  in
    search 0 (Array.length a)

(* The CID of a code. With no mapping (identity), the code is the CID. If
   there is a mapping, but the code is not in it, the CID is 0 (.notdef). *)
let cid_of_code font_data code nbytes =
  match font_data.cidmap with
  | [] -> code
  | tables ->
      let rec find = function
        | [] -> 0
        | t::ts -> match find_cid_range t nbytes code with Some cid -> cid | None -> find ts
      in
        find tables

let rec optimise_capital_tj l =
  match cleavewhile (function Pdf.String _ -> true | _ -> false) l with
  | [], [] -> []
  | [], more ->
      begin match cleavewhile (function Pdf.Real _ -> true | _ -> false) l with
      | [], more -> optimise_capital_tj more
      | reals, more -> Pdf.Real (fold_left ( +. ) 0. (map (function Pdf.Real r -> r | _ -> assert false) reals))::optimise_capital_tj more
      end
  | strings, more -> Pdf.String (String.concat "" (map (function Pdf.String s -> s | _ -> assert false) strings))::optimise_capital_tj more

let optimise_tj = function
  | Pdfops.Op_Tj s -> Pdfops.Op_Tj s
  | Pdfops.Op_TJ t ->
      begin match optimise_capital_tj (Pdfops.tj_to_list t) with
      | [Pdf.String s] -> Pdfops.Op_Tj s
      | tj -> Pdfops.Op_TJ (Pdfops.tj_of_list tj)
      end
  | _ -> assert false

let tj_we_deleted = ref false

let process_tj ~f ~stack ~state ~resources s =
  let fontobj = !state.text_state.font_data.fontobj in
  let character_spacing = !state.text_state.character_spacing in
  let word_spacing = !state.text_state.word_spacing in
  let font_size = !state.text_state.font_size in
  let vertical = vertical fontobj in
  let debug = false in
  if debug then Printf.printf "process_tj %S\n" s;
  let codes = codes_of_string !state.text_state.font_data s in
  if debug then begin flprint "CODES: "; iter (fun (c, _) -> Printf.printf "%i " c) codes; flprint "\n" end;
  let divisor =
    match fontobj with
    | Pdftext.SimpleFont {fonttype = Pdftext.Type3 _ } -> 1.
    | _ -> 1000.
  in
  let widths =
    map
      (fun (code, b) ->
         let cid = match fontobj with Pdftext.CIDKeyedFont _ -> cid_of_code !state.text_state.font_data code (String.length b) | _ -> code in
         let w, w0, pvx, pvy = width_of_charcode fontobj cid !state.text_state.font_data.table in
           w /. divisor, w0 /. divisor, pvx /. divisor, pvy /. divisor)
      codes
  in
  let ascent, descent = let a, b = !state.text_state.font_data.extra_metrics in (a /. divisor, b /. divisor) in
    if debug then
      begin
        flprint "WIDTHS: "; iter (fun (a, b, c, d) -> Printf.printf "%f %f (%f %f) " a b c d) widths; flprint "\n";
        Printf.printf "ascent = %f, descent = %f\n" ascent descent
      end;
    (* Word spacing applies only to the single-byte code 32 (ISO 32000 9.3.3). *)
    let is_space b = b = " " in
    let op_of_triples triples =
      if List.for_all (function (_, _, _, true) -> true | _ -> false) triples then
        let total_width =
          ~-.(fold_left ( +. ) 0. (map (fun (_, b, w, _) -> w +. character_spacing /. !state.text_state.font_size +. (if is_space b then 1. else 0.) *. word_spacing /. !state.text_state.font_size) triples) *. 1000.)
        in
          Pdfops.Op_TJ (Pdfops.tj_of_list [Pdf.Real total_width])
      else if List.for_all (function (_, _, _, false) -> true | _ -> false) triples then
        Pdfops.Op_Tj s
      else
        let compose_tj_group = function
          | [] -> assert false
          | (_, _, _, false)::_ as l -> Pdf.String (String.concat "" (map (fun (_, b, _, _) -> b) l))
          | (_, _, _, true)::_ as l ->
              Pdf.Real (~-.(fold_left ( +. ) 0. (map (fun (_, b, w, _) -> w +. character_spacing /. !state.text_state.font_size +. (if is_space b then 1. else 0.) *. word_spacing /. !state.text_state.font_size) l)) *. 1000.)
        in
          let groups = split_around_two (fun (_, _, _, f_result) (_, _, _, f_result') -> f_result <> f_result') triples in
            Pdfops.Op_TJ (Pdfops.tj_of_list (map compose_tj_group groups))
    in
    let triples =
      map2
        (fun (c, b) (w, w0, pvx, pvy) ->
          let t_params =
            {Pdftransform.a = font_size *. !state.text_state.horizontal_scaling;
             Pdftransform.b = 0.;
             Pdftransform.c = 0.;
             Pdftransform.d = font_size;
             Pdftransform.e = 0.;
             Pdftransform.f = !state.text_state.rise}
          in
          let t_rm = Pdftransform.matrix_compose !state.ctm (Pdftransform.matrix_compose !state.text_state.t_m t_params) in
          (* The glyph's horizontal-mode origin is at the current point minus the position vector. *)
          let (x0, y0) = Pdftransform.transform_matrix t_rm (0. -. pvx, descent -. pvy) in
          let (x1, y1) = Pdftransform.transform_matrix t_rm (0. -. pvx, ascent -. pvy) in
          let (x2, y2) = Pdftransform.transform_matrix t_rm (w0 -. pvx, ascent -. pvy) in
          let (x3, y3) = Pdftransform.transform_matrix t_rm (w0 -. pvx, descent -. pvy) in
            if debug then begin flprint "BOX: "; Printf.printf "%f %f %f %f %f %f %f %f\n" x0 y0 x1 y1 x2 y2 x3 y3 end;
            let f_result = f {state = copystate !state; content = Glyph c; bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} in
            if f_result then set tj_we_deleted;
            let tx =
              if vertical then 0. else
                (w *. font_size +. character_spacing +.
                (if is_space b then 1. else 0.) *. word_spacing) *. !state.text_state.horizontal_scaling
            in
            let ty =
              if vertical then
                w *. font_size +. character_spacing +. (if is_space b then 1. else 0.) *. word_spacing
              else
                0.
            in
              !state.text_state.t_m <- Pdftransform.matrix_compose !state.text_state.t_m (Pdftransform.mktranslate tx ty);
              (c, b, w, f_result))
        codes
        widths
      in
        op_of_triples triples

let process_capital_tj ~f ~stack ~state ~resources elts =
  let vertical = vertical !state.text_state.font_data.fontobj in
  let debug = false (* !state.text_state.font = "/C0_0" && vertical *) in
  if debug then flprint "process_capital_tj...\n";
  flatten
    (map
      (function
       | Pdf.String s ->
           (match process_tj ~f ~stack ~state ~resources s with Pdfops.Op_Tj s -> [Pdf.String s] | Pdfops.Op_TJ t -> Pdfops.tj_to_list t | _ -> assert false)
       | Pdf.Real n ->
           let tx = if vertical then 0.  else (~-.n /. 1000.) *. !state.text_state.horizontal_scaling *. !state.text_state.font_size in
           let ty = if vertical then (~-.n /. 1000.) *. !state.text_state.font_size else 0. in
             !state.text_state.t_m <- Pdftransform.matrix_compose !state.text_state.t_m (Pdftransform.mktranslate tx ty);
             [Pdf.Real n]
       | _ -> [])
      elts)

let read_tiling_pattern pdf patterndict name pattern =
  match Pdf.indirect_number pdf name patterndict with
  | Some tiling_objnum ->
      Some
        (if Pdf.lookup_direct pdf "/PaintType" pattern = Some (Pdf.Integer 2)
           then UncolouredTilingPattern {tiling_objnum}
           else ColouredTilingPattern {tiling_objnum})
  | None -> None

let read_function_shading pdf shading =
  let funshading_domain =
    match Pdf.lookup_direct pdf "/Domain" shading with
    | Some (Pdf.Array [a; b; c; d]) -> Pdf.getnum pdf a, Pdf.getnum pdf b, Pdf.getnum pdf c, Pdf.getnum pdf d
    | _ -> 0., 1., 0., 1.
  and funshading_matrix =
    Pdf.parse_matrix pdf "/Matrix" shading
  and funshading_function =
    try
      Pdffun.parse_function pdf (Pdf.lookup_fail "No function found" pdf "/Function" shading)
    with
      _ -> {Pdffun.func = Calculator []; domain = []; range = None}
  in
    FunctionShading
      {funshading_domain;
       funshading_matrix;
       funshading_function}

let read_radial_shading pdf shading =
  let radialshading_coords =
    match Pdf.lookup_direct pdf "/Coords" shading with
    | Some (Pdf.Array [a; b; c; d; e; f]) ->
        Pdf.getnum pdf a, Pdf.getnum pdf b, Pdf.getnum pdf c, Pdf.getnum pdf d, Pdf.getnum pdf e, Pdf.getnum pdf f
    | _ ->
        (0., 0., 0., 0., 0., 0.)
  and radialshading_domain =
    match Pdf.lookup_direct pdf "/Domain" shading with
    | Some (Pdf.Array [a; b]) -> Pdf.getnum pdf a, Pdf.getnum pdf b
    | _ -> 0., 1.
  and radialshading_function =
    match Pdf.lookup_direct pdf "/Function" shading with
    | Some (Pdf.Array fs) -> map (Pdffun.parse_function pdf) fs
    | Some f -> [Pdffun.parse_function pdf f]
    | _ -> [{Pdffun.func = Calculator []; domain = []; range = None}]
  and radialshading_extend =
    match Pdf.lookup_direct pdf "/Extend" shading with
    | Some (Pdf.Array [Pdf.Boolean a; Pdf.Boolean b]) -> a, b
    | _ -> false, false
  in
    RadialShading
      {radialshading_coords;
       radialshading_domain;
       radialshading_function;
       radialshading_extend}

let read_axial_shading pdf shading =
  let axialshading_coords =
    match Pdf.lookup_direct pdf "/Coords" shading with
    | Some (Pdf.Array [a; b; c; d]) ->
        Pdf.getnum pdf a, Pdf.getnum pdf b, Pdf.getnum pdf c, Pdf.getnum pdf d
    | _ -> 0., 0., 0., 0.
  and axialshading_domain =
    match Pdf.lookup_direct pdf "/Domain" shading with
    | Some (Pdf.Array [a; b]) -> Pdf.getnum pdf a, Pdf.getnum pdf b
    | _ -> 0., 1.
  and axialshading_function =
    match Pdf.lookup_direct pdf "/Function" shading with
    | Some (Pdf.Array fs) -> map (Pdffun.parse_function pdf) fs
    | Some f -> [Pdffun.parse_function pdf f]
    | _ -> [{Pdffun.func = Calculator []; domain = []; range = None}]
  and axialshading_extend =
    match Pdf.lookup_direct pdf "/Extend" shading with
    | Some (Pdf.Array [Pdf.Boolean a; Pdf.Boolean b]) -> a, b
    | _ -> false, false
  in
    AxialShading
      {axialshading_coords;
       axialshading_domain;
       axialshading_function;
       axialshading_extend}

(* Read a shading pattern *)
let read_shading pdf shading_matrix shading_extgstate shading =
  let shading_colourspace =
    match Pdf.lookup_direct pdf "/colourSpace" shading with 
    | Some cs -> cs
    | None -> Pdf.Null
  and shading_background =
    Pdf.lookup_direct pdf "/Background" shading
  and shading_bbox =
    Pdf.lookup_direct pdf "/BBox" shading
  and shading_antialias =
    match Pdf.lookup_direct pdf "/BBox" shading with
    | Some (Pdf.Boolean true) -> true
    | _ -> false
  in
    let shading =
      match Pdf.lookup_direct pdf "/ShadingType" shading with
      | Some Pdf.Integer 1 -> read_function_shading pdf shading
      | Some Pdf.Integer 3 -> read_radial_shading pdf shading
      | Some Pdf.Integer 2 -> read_axial_shading pdf shading
      | Some Pdf.Integer 4 -> FreeFormGouraudShading
      | Some Pdf.Integer 5 -> LatticeFormGouraudShading
      | Some Pdf.Integer 6 -> CoonsPatchMesh
      | Some Pdf.Integer 7 -> TensorProductPatchMesh
      | _ -> TensorProductPatchMesh
    in
      {shading_colourspace;
       shading_background;
       shading_bbox;
       shading_antialias;
       shading_matrix;
       shading_extgstate;
       shading}

let read_shading_pattern pdf p =
  let matrix = Pdf.parse_matrix pdf "/Matrix" p
  and extgstate =
    match Pdf.lookup_direct pdf "/ExtGState" p with
    | Some (Pdf.Dictionary _ as d) -> d
    | _ -> Pdf.Dictionary []
  in
    match Pdf.lookup_direct pdf "/Shading" p with
    | Some shading ->
        ShadingPattern (read_shading pdf matrix extgstate shading)
    | _ ->
        raise (Pdf.PDFError "No shading dictionary")

let read_pattern pdf resources name =
  match Pdf.lookup_direct pdf "/Pattern" resources with
  | None -> None
  | Some patterndict ->
      match Pdf.lookup_direct pdf name patterndict with
      | None -> None
      | Some pattern ->
          match Pdf.lookup_direct pdf "/PatternType" pattern with
          | Some (Pdf.Integer 1) -> read_tiling_pattern pdf patterndict name pattern
          | Some (Pdf.Integer 2) -> Some (read_shading_pattern pdf pattern)
          | _ -> None

let bbox_of_segment = function
  | Straight ((x1, y1), (x2, y2)) ->
      fmin x1 x2, fmax x1 x2, fmin y1 y2, fmax y1 y2
  | Bezier ((x1, y1), (x2, y2), (x3, y3), (x4, y4)) ->
      fmin (fmin x1 x2) (fmin x3 x4), fmax (fmax x1 x2) (fmax x3 x4),
      fmin (fmin y1 y2) (fmin y3 y4), fmax (fmax y1 y2) (fmax y3 y4)

let bbox_of_path (_, subpaths) =
  let segments = flatten (map (function (_, _, l) -> l) subpaths) in
    if segments = [] then None else
      let boxes = map bbox_of_segment segments in
        Some (fold_left box_union_float (hd boxes) (tl boxes))

let transform_path m (w, subpaths) =
  let transform_point (x, y) = Pdftransform.transform_matrix m (x, y) in
  let transform_segment = function
  | Straight (a, b) -> Straight (transform_point a, transform_point b)
  | Bezier (a, b, c, d) -> Bezier (transform_point a, transform_point b, transform_point c, transform_point d)
  in
    (w, map (fun (h, c, segments) -> (h, c, map transform_segment segments)) subpaths)

(* Find the last of the clipping boxes, for bad shadings. *)
let clip_bbox paths =
  let bboxes = option_map bbox_of_path paths in
    Some (hd bboxes)

(* The area (minx, maxx, miny, maxy) painted by the current path, allowing for the line width if stroking. *)
let painted_area ~stroking ~state =
  match bbox_of_path (transform_path !state.ctm !state.path.path) with
  | None -> None
  | Some (minx, maxx, miny, maxy) ->
      if stroking then
         let dx0, dy0 = Pdftransform.transform_matrix !state.ctm (0., 0.) in
         let dx1, dy1 = Pdftransform.transform_matrix !state.ctm (!state.line_width, !state.line_width) in
         let dx, dy = fabs (dx1 -. dx0), fabs (dy1 -. dy0) in
           Some (minx -. dx /. 2., maxx +. dx /. 2., miny -. dy /. 2., maxy +. dy /. 2.)
      else
        Some (minx, maxx, miny, maxy)

let emit_path_bounding_box ~content ~stroking ~f ~state =
  let bbox =
    match content with
    | Clip | Shading _ -> clip_bbox !state.clipping_path
    | _ -> painted_area ~stroking ~state
  in
    match bbox with
    | None -> false
    | Some (minx, maxx, miny, maxy) ->
        f ({state = copystate !state; content; bounding_box = Quad (minx, miny, minx, maxy, maxx, maxy, maxx, miny)})

(* Given an image object number and coordinates within that image, call out to imagemagick to redact the given rectangle. *)
let rec chop_image pdf ~helpers objnum ctm (x0, y0, x1, y1, x2, y2, x3, y3) =
  let image = Pdf.lookup_obj pdf objnum in
  let w =
    match Pdf.lookup_direct pdf "/Width" image with
    | Some (Pdf.Integer i) -> i
    | _ -> raise Exit
  in
  let h =
    match Pdf.lookup_direct pdf "/Height" image with
    | Some (Pdf.Integer i) -> i
    | _ -> raise Exit
  in
  let minx, miny, maxx, maxy =
    let inverse = Pdftransform.matrix_invert ctm in
      let x0, y0 = Pdftransform.transform_matrix inverse (x0, y0) in
      let x1, y1 = Pdftransform.transform_matrix inverse (x1, y1) in
      let x2, y2 = Pdftransform.transform_matrix inverse (x2, y2) in
      let x3, y3 = Pdftransform.transform_matrix inverse (x3, y3) in
      let minx = fmin (fmin x0 x1) (fmin x2 x3) in 
      let miny = fmin (fmin y0 y1) (fmin y2 y3) in 
      let maxx = fmax (fmax x0 x1) (fmax x2 x3) in 
      let maxy = fmax (fmax y0 y1) (fmax y2 y3) in 
        minx *. float w, miny *. float h, maxx *. float w, maxy *. float h
  in
    (*Printf.printf "Image path in image space (%f %f %f %f)\n" minx miny maxx maxy;*)
    Cpdfimage.redact
      pdf
      ~objnum
      ~path_to_jbig2dec:helpers.path_to_jbig2dec
      ~path_to_convert:helpers.path_to_convert
      ~path_to_jbig2enc:helpers.path_to_jbig2enc
      ~color:helpers.color
      ~path:(minx, miny, maxx, maxy)
  &&
    begin
      (* Alternate images would still show the unredacted image, so remove them. *)
      begin match Pdf.lookup_obj pdf objnum with
      | Pdf.Stream ({contents = (d, s)} as r) when Pdf.lookup_direct pdf "/Alternates" d <> None ->
          r := (Pdf.remove_dict_entry d "/Alternates", s)
      | _ -> ()
      end;
      true
    end
  &&
    match Pdf.lookup_immediate "/Mask" image, Pdf.lookup_immediate "/SMask" image with
    | Some (Pdf.Indirect i), _ | _, Some (Pdf.Indirect i) ->
        chop_image pdf ~helpers i ctm (x0, y0, x1, y1, x2, y2, x3, y3) 
    | _ -> true

(* Storage for images to remove. *)
let to_remove = ref []

(* Tiling patterns being processed, to stop a pattern which uses itself looping. *)
let patterns_in_progress = null_hash ()

(* TODO Allow this to expand operations, optionally e.g for -remove-xobjects.
   TODO Allow filtering on object, but also on ops (only one of these options at a time though).
   TODO Allow iter and map to save creating all the sublists?
   TODO Change to take all ops not just one op? Does this help with the compressor? *)
let rec process_op ~pdf ~helpers ~f ~stack ~state ~resources op =
  match op with
  | Pdfops.Op_w f ->
      !state.line_width <- f;
      [op]
  | Pdfops.Op_J i ->
      !state.line_cap <- i;
      [op]
  | Pdfops.Op_j i ->
      !state.line_join <- i;
      [op]
  | Pdfops.Op_M f ->
      !state.miter_limit <- f;
      [op]
  | Pdfops.Op_d (fl, f) ->
      !state.dash_pattern <- (fl, f);
      [op]
  | Pdfops.Op_ri s ->
      !state.rendering_intent <- s;
      [op]
  | Pdfops.Op_i f ->
      !state.flatness <- f;
      [op]
  | Pdfops.Op_gs s ->
      read_graphics_state_dictionary ~pdf ~helpers ~f ~stack ~state ~resources s;
      [op]
  | Pdfops.Op_q ->
      push_statestack stack !state;
      [op]
  | Pdfops.Op_Q ->
      pop_statestack stack state;
      [op]
  | Pdfops.Op_cm m ->
      !state.ctm <- Pdftransform.matrix_compose !state.ctm m;
      [op]
  | Pdfops.Op_m {Pdfops.x; y} ->
      begin match !state.partial_path with
      | PartialPath (sp, cp, segs, subpaths) ->
          !state.partial_path <-
            if segs = []
              then PartialPath ((x, y), (x, y), [], subpaths)
              else PartialPath ((x, y), (x, y), [], (Not_hole, Open, rev segs)::subpaths)
      | _ ->
          !state.partial_path <- PartialPath ((x, y), (x, y), [], [])
      end;
      [op]
  | Pdfops.Op_l {Pdfops.x; y} ->
      begin match !state.partial_path with 
      | PartialPath (sp, cp, segs, subpaths) ->
          !state.partial_path <- PartialPath (sp, (x, y), Straight (cp, (x, y))::segs, subpaths)
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_c {Pdfops.x1 = a; y1 = b; x2 = c; y2 = d; x3 = e; y3 = f} ->
      begin match !state.partial_path with 
      | PartialPath (sp, cp, segs, subpaths) ->
          let ep = (e, f) in
          let curve = Bezier (cp, (a, b), (c, d), ep) in
            !state.partial_path <- PartialPath (sp, ep, curve::segs, subpaths)
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_v (a, b, c, d) ->
      begin match !state.partial_path with 
      | PartialPath (sp, cp, segs, subpaths) ->
          let ep = (c, d) in
          let curve = Bezier (cp, cp, (a, b), ep) in
            !state.partial_path <- PartialPath (sp, ep, curve::segs, subpaths)
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_y (a, b, c, d) ->
      begin match !state.partial_path with 
      | PartialPath (sp, cp, segs, subpaths) ->
          let ep = (c, d) in
          let curve = Bezier (cp, (a, b), ep, ep) in
            !state.partial_path <- PartialPath (sp, ep, curve::segs, subpaths)
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_h ->
      begin match !state.partial_path with 
      | PartialPath (sp, cp, segs, subpaths) ->
          !state.partial_path <- PartialPath (sp, sp, [], (Not_hole, Closed, rev segs)::subpaths)
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_s ->
      ignore (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) [Pdfops.Op_h]);
      process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_S
  | Pdfops.Op_b ->
      ignore (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) [Pdfops.Op_h]);
      process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_B
  | Pdfops.Op_b' ->
      ignore (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) [Pdfops.Op_h]);
      process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_B'
  | Pdfops.Op_f | Pdfops.Op_F ->
      ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_h);
      begin match !state.partial_path with
      | PartialPath (sp, cp, segs, subpaths) ->
          (* segs is empty, due to [Op_h] *)
          !state.partial_path <- NoPartial;
          !state.path <- {filled = true; stroked = false; path = (NonZero, rev subpaths)};
          (* Process any pattern even if the path is removed, since the pattern stays in the file. *)
          paint_with_patterns ~pdf ~helpers ~f ~state ~fill:!state.path.filled ~stroke:!state.path.stroked (painted_area ~stroking:false ~state);
          if emit_path_bounding_box ~content:(Path !state.path) ~stroking:false ~f ~state then [Pdfops.Op_n; Pdfops.Op_MP "/CPDF_REMOVED_PATH"] else [op]
      | _ -> [op]
      end
  | Pdfops.Op_S ->
      begin match !state.partial_path with
      | PartialPath (sp, cp, segs, subpaths) ->
          if segs = [] then
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = false; stroked = true; path = (EvenOdd, rev subpaths)}
            end
          else
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = false; stroked = true; path = (EvenOdd, rev ((Not_hole, Open, rev segs)::subpaths))}
            end;
          (* Process any pattern even if the path is removed, since the pattern stays in the file. *)
          paint_with_patterns ~pdf ~helpers ~f ~state ~fill:!state.path.filled ~stroke:!state.path.stroked (painted_area ~stroking:true ~state);
          if emit_path_bounding_box ~content:(Path !state.path) ~stroking:true ~f ~state then [Pdfops.Op_n; Pdfops.Op_MP "/CPDF_REMOVED_PATH"] else [op]
      | _ -> [op]
      end
  | Pdfops.Op_B ->
      begin match !state.partial_path with
      | PartialPath (sp, cp, segs, subpaths) ->
          if segs = [] then
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = true; stroked = true; path = (NonZero, rev subpaths)}
            end
          else
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = true; stroked = true; path = (NonZero, rev ((Not_hole, Open, rev segs)::subpaths))}
            end;
          (* Process any pattern even if the path is removed, since the pattern stays in the file. *)
          paint_with_patterns ~pdf ~helpers ~f ~state ~fill:!state.path.filled ~stroke:!state.path.stroked (painted_area ~stroking:true ~state);
          if emit_path_bounding_box ~content:(Path !state.path) ~stroking:true ~f ~state then [Pdfops.Op_n; Pdfops.Op_MP "/CPDF_REMOVED_PATH"] else [op]
      | _ -> [op]
      end
  | Pdfops.Op_B' ->
      ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_h);
      begin match !state.partial_path with
      | PartialPath (sp, cp, segs, subpaths) ->
          if segs = [] then
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = true; stroked = true; path = (EvenOdd, rev subpaths)}
            end
          else
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = true; stroked = true; path = (EvenOdd, rev ((Not_hole, Open, rev segs)::subpaths))}
            end;
          (* Process any pattern even if the path is removed, since the pattern stays in the file. *)
          paint_with_patterns ~pdf ~helpers ~f ~state ~fill:!state.path.filled ~stroke:!state.path.stroked (painted_area ~stroking:true ~state);
          if emit_path_bounding_box ~content:(Path !state.path) ~stroking:true ~f ~state then [Pdfops.Op_n; Pdfops.Op_MP "/CPDF_REMOVED_PATH"] else [op]
      | _ -> [op]
      end
  | Pdfops.Op_f' ->
      begin match !state.partial_path with
      | PartialPath (sp, cp, segs, subpaths) ->
          if segs = [] then
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = true; stroked = false; path = (EvenOdd, rev subpaths)}
            end
          else
            begin
              !state.partial_path <- NoPartial;
              !state.path <- {filled = true; stroked = false; path = (EvenOdd, rev ((Not_hole, Open, rev segs)::subpaths))}
            end;
          (* Process any pattern even if the path is removed, since the pattern stays in the file. *)
          paint_with_patterns ~pdf ~helpers ~f ~state ~fill:!state.path.filled ~stroke:!state.path.stroked (painted_area ~stroking:false ~state);
          if emit_path_bounding_box ~content:(Path !state.path) ~stroking:false ~f ~state then [Pdfops.Op_n; Pdfops.Op_MP "/CPDF_REMOVED_PATH"] else [op]
      | _ -> [op]
      end
  | Pdfops.Op_n ->
      ignore (emit_path_bounding_box ~content:Clip ~stroking:false ~f ~state);
      !state.partial_path <- NoPartial;
      [op]
  | Pdfops.Op_re {Pdfops.rx = x; ry = y; rw = w; rh = h} ->
      ignore
        (map
          (process_op ~pdf ~helpers ~f ~stack ~state ~resources)
          [Pdfops.Op_m {Pdfops.x; y}; Pdfops.Op_l {Pdfops.x = x +. w; y = y}; Pdfops.Op_l {Pdfops.x = x +. w; y = y +. h}; Pdfops.Op_l {Pdfops.x = x; y = y +. h}; Pdfops.Op_h]);
      [op]
  | Pdfops.Op_W ->
      begin match !state.partial_path with
      | PartialPath (_, _, segments, subpaths) ->
          if segments = [] && subpaths = [] then () else
            let path =
              if segments <> []
                then (Not_hole, Closed, rev segments)::subpaths
                else subpaths
            in
              !state.clipping_path <- transform_path !state.ctm (NonZero, path)::!state.clipping_path
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_W' ->
      begin match !state.partial_path with
      | PartialPath (_, _, segments, subpaths) ->
          if segments = [] && subpaths = [] then () else
            let path =
              if segments <> []
                then (Not_hole, Closed, rev segments)::subpaths
                else subpaths
            in
              !state.clipping_path <- transform_path !state.ctm (EvenOdd, path)::!state.clipping_path
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_BT ->
      !state.text_state.t_m <- Pdftransform.i_matrix;
      !state.text_state.t_lm <- Pdftransform.i_matrix;
      !state.mode <- Text;
      [op]
  | Pdfops.Op_ET ->
      !state.mode <- Graphics;
      [op]
  | Pdfops.Op_Tc f ->
      !state.text_state.character_spacing <- f;
      [op]
  | Pdfops.Op_Tw f ->
      !state.text_state.word_spacing <- f;
      [op]
  | Pdfops.Op_Tz f ->
      !state.text_state.horizontal_scaling <- (f /. 100.);
      [op]
  | Pdfops.Op_TL f ->
      !state.text_state.leading <- f;
      [op]
  | Pdfops.Op_Tf (s, f) ->
      !state.text_state.font <- s;
      !state.text_state.font_size <- f;
      (* Fonts are cached by object number, not by name: the same name may
         mean different fonts in different resource dictionaries, for example
         those of a page and of a Form XObject it draws. The cache is shared by
         every state, including those saved by q, so it must not depend on
         where we are. A font which is not an indirect object is not cached. *)
      begin match Pdf.lookup_direct pdf "/Font" resources with
      | Some fontdict ->
          let key = match Pdf.indirect_number pdf s fontdict with Some n -> Some (string_of_int n) | None -> None in
          begin match
            match key with Some k -> Hashtbl.find_opt !state.text_state.font_cache k | None -> None
          with
          | Some font_data ->
              !state.text_state.font_data <- font_data
          | None ->
              begin match Pdf.lookup_direct pdf s fontdict with
              | Some font ->
                  let fontobj = Pdftext.read_font pdf font in
                  let font_data = make_font_data pdf font fontobj in
                    !state.text_state.font_data <- font_data;
                    begin match key with Some k -> Hashtbl.replace !state.text_state.font_cache k font_data | None -> () end
              | None -> Pdfe.log "Font not found\n"
              end
          end
      | None -> Pdfe.log "Font not found\n"
      end;
      [op]
  | Pdfops.Op_Tr i ->
      !state.text_state.rendering_mode <- i;
      [op]
  | Pdfops.Op_Ts f ->
      !state.text_state.rise <- f;
      [op]
  | Pdfops.Op_Td {Pdfops.x = f1; y = f2} ->
      !state.text_state.t_lm <- Pdftransform.matrix_compose !state.text_state.t_lm (Pdftransform.mktranslate f1 f2);
      !state.text_state.t_m <- !state.text_state.t_lm;
      [op]
  | Pdfops.Op_TD {Pdfops.x = f1; y = f2} ->
      ignore (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) [(Pdfops.Op_TL ~-.f2); (Pdfops.Op_Td {Pdfops.x = f1; y = f2})]);
      [op]
  | Pdfops.Op_Tm m ->
      !state.text_state.t_m <- m;
      !state.text_state.t_lm <- m;
      [op]
  | Pdfops.Op_T' ->
      ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_TD {Pdfops.x = 0.; y = ~-.(!state.text_state.leading)}));
      [op]
  | Pdfops.Op_Tj s ->
      clear tj_we_deleted;
      let op = optimise_tj (process_tj ~f ~stack ~state ~resources s) in
      let marker = if !tj_we_deleted then [Pdfops.Op_MP "/CPDF_REMOVED_TEXT"] else [] in
        paint_text_with_patterns ~pdf ~helpers ~f ~state;
        marker @ [op]
  | Pdfops.Op_TJ t ->
      clear tj_we_deleted;
      let op = Pdfops.Op_TJ (Pdfops.tj_of_list (optimise_capital_tj (process_capital_tj ~f ~stack ~state ~resources (Pdfops.tj_to_list t)))) in
      let marker = if !tj_we_deleted then [Pdfops.Op_MP "/CPDF_REMOVED_TEXT"] else [] in
        paint_text_with_patterns ~pdf ~helpers ~f ~state;
        marker @ [op]
  | Pdfops.Op_' s ->
      ignore (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) [Pdfops.Op_T']);
      Pdfops.Op_T'::process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_Tj s)
  | Pdfops.Op_'' (f1, f2, s) ->
      ignore (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) [(Pdfops.Op_Tw f1); (Pdfops.Op_Tc f2)]);
      Pdfops.Op_Tw f1::Pdfops.Op_Tc f2::process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_' s)
  | Pdfops.Op_d0 {Pdfops.x = f1; y = f2} ->
      !state.d0 <- Some (f1, f2);
      [op]
  | Pdfops.Op_d1 (f1, f2, f3, f4, f5, f6) ->
      !state.d1 <- Some (f1, f2, f3, f4, f5, f6);
      [op]
  | Pdfops.Op_CS s ->
      !state.colourspace_stroke <- Pdfspace.read_colourspace pdf resources (Pdf.Name s);
      !state.colour_stroke <- initial_colour pdf resources (Pdf.Name s);
      [op]
  | Pdfops.Op_cs s ->
      !state.colourspace_non_stroke <- Pdfspace.read_colourspace pdf resources (Pdf.Name s);
      !state.colour_non_stroke <- initial_colour pdf resources (Pdf.Name s);
      [op]
  | Pdfops.Op_SC fl | Pdfops.Op_SCN fl ->
      !state.colour_stroke <- Floats fl;
      [op]
  | Pdfops.Op_sc fl | Pdfops.Op_scn fl ->
      !state.colour_non_stroke <- Floats fl;
      [op]
  | Pdfops.Op_scnName (s, fl) ->
      begin match !state.colourspace_non_stroke with
      | Pdfspace.Pattern | Pdfspace.PatternWithBaseColourspace _ ->
          begin match read_pattern pdf resources s with
          | Some pattern -> !state.colour_non_stroke <- Pattern pattern
          (* A pattern we cannot read is recorded by name, so that the state still changes. *)
          | None -> !state.colour_non_stroke <- Named (s, fl)
          end
      | _ -> 
          !state.colour_non_stroke <- Named (s, fl)
      end;
      [op]
  | Pdfops.Op_SCNName (s, fl) ->
      begin match !state.colourspace_stroke with
      | Pdfspace.Pattern | Pdfspace.PatternWithBaseColourspace _ ->
          begin match read_pattern pdf resources s with
          | Some pattern -> !state.colour_stroke <- Pattern pattern
          | None -> !state.colour_stroke <- Named (s, fl)
          end
      | _ -> 
          !state.colour_stroke <- Named (s, fl)
      end;
      [op]
  | Pdfops.Op_G f ->
      !state.colourspace_stroke <- Pdfspace.DeviceGray;
      !state.colour_stroke <- Floats [f];
      [op]
  | Pdfops.Op_g f ->
      !state.colourspace_non_stroke <- Pdfspace.DeviceGray;
      !state.colour_non_stroke <- Floats [f];
      [op]
  | Pdfops.Op_RG {Pdfops.red = f1; green = f2; blue = f3} ->
      !state.colourspace_stroke <- Pdfspace.DeviceRGB;
      !state.colour_stroke <- Floats [f1; f2; f3];
      [op]
  | Pdfops.Op_rg {Pdfops.red = f1; green = f2; blue = f3} ->
      !state.colourspace_non_stroke <- Pdfspace.DeviceRGB;
      !state.colour_non_stroke <- Floats [f1; f2; f3];
      [op]
  | Pdfops.Op_K {Pdfops.cyan = f1; magenta = f2; yellow = f3; black = f4} ->
      !state.colourspace_stroke <- Pdfspace.DeviceCMYK;
      !state.colour_stroke <- Floats [f1; f2; f3; f4];
      [op]
  | Pdfops.Op_k {Pdfops.cyan = f1; magenta = f2; yellow = f3; black = f4} ->
      !state.colourspace_non_stroke <- Pdfspace.DeviceCMYK;
      !state.colour_non_stroke <- Floats [f1; f2; f3; f4];
      [op]
  | Pdfops.Op_sh s ->
      begin try
        let shadingdict = Pdf.lookup_fail "no /Shading" pdf "/Shading" resources in
        let shading = Pdf.lookup_fail "named shading not found" pdf s shadingdict in
        let shading = read_shading pdf Pdftransform.i_matrix Pdf.Null shading in
          begin match shading.shading_bbox with
          | Some r ->
              (*flprint "bounded shading...\n";*)
              begin try
                let minx, miny, maxx, maxy = Pdf.parse_rectangle pdf r in
                  (*Printf.printf "bounded shading %f %f %f %f\n" minx miny maxx maxy;*)
                let x0, y0 = Pdftransform.transform_matrix !state.ctm (minx, miny) in
                let x1, y1 = Pdftransform.transform_matrix !state.ctm (maxx, maxy) in
                  (*Printf.printf "transformed shading %f %f %f %f\n" x0 y0 x1 y1;*)
                  let minx = fmin x0 x1 in 
                  let miny = fmin y0 y1 in 
                  let maxx = fmax x0 x1 in 
                  let maxy = fmax y0 y1 in 
                  if f {state = copystate !state; content = Shading s; bounding_box = Quad (minx, miny, minx, maxy, maxx, maxy, maxx, miny)} then [] else [op]
              with
                _ -> [op]
              end
          | None ->
              (* This is an unbounded shading, not recommended. So we use the current clipping path. *)
              if emit_path_bounding_box ~content:(Shading s) ~stroking:false ~f ~state then [] else [op]
          end
      with
        _ -> [op]
      end
  | Pdfops.InlineImage (dict, _, data) ->
      let x0, y0 = Pdftransform.transform_matrix !state.ctm (0., 0.) in
      let x1, y1 = Pdftransform.transform_matrix !state.ctm (0., 1.) in
      let x2, y2 = Pdftransform.transform_matrix !state.ctm (1., 1.) in
      let x3, y3 = Pdftransform.transform_matrix !state.ctm (1., 0.) in
        if f {state = copystate !state; content = InlineImage (dict, data); bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} then [Pdfops.Op_MP "/CPDF_REMOVED_INLINE_IMAGE"] else [op]
  | Pdfops.Op_Do s ->
      begin match Pdf.lookup_direct pdf "/XObject" resources with
      | Some d ->
          (*Printf.printf "%s\n" (Pdfwrite.string_of_pdf d);*)
          begin match Pdf.indirect_number pdf s d, Pdf.lookup_direct pdf s d with
          | _, (Some Pdf.Null | None) -> [] (* We may already have removed this image! *)
          | Some xobjnum, Some xobj ->
              (*Printf.printf "%s\n%!" (Pdfwrite.string_of_pdf (Pdf.direct pdf xobj));*)
              begin match Pdf.lookup_direct pdf "/Subtype" xobj with
              | Some (Pdf.Name "/Image") ->
                  let x0, y0 = Pdftransform.transform_matrix !state.ctm (0., 0.) in
                  let x1, y1 = Pdftransform.transform_matrix !state.ctm (0., 1.) in
                  let x2, y2 = Pdftransform.transform_matrix !state.ctm (1., 1.) in
                  let x3, y3 = Pdftransform.transform_matrix !state.ctm (1., 0.) in
                  let r = ref None in
                  (* If the image is a structure content item, record its /StructParent in the marker, since the image may be about to be removed. *)
                  let image_marker name =
                    match Pdf.lookup_direct pdf "/StructParent" xobj with
                    | Some (Pdf.Integer n) -> Pdfops.Op_DP (name, Pdf.Dictionary [("/StructParent", Pdf.Integer n)])
                    | _ -> Pdfops.Op_MP name
                  in
                  let out_1 = f {state = copystate !state; content = Image (s, false, ref None); bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} in
                  let out_2 = f {state = copystate !state; content = Image (s, true, r); bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} in
                    (*Printf.printf
                      "out_1 (not chop checking) = %b, out_2 (chop checking) = %b, !r = %s\n"
                      out_1 out_2
                      (match !r with None -> "None" | Some (minx, miny, maxx, maxy) -> Printf.sprintf "Some %f %f %f %f" minx miny maxx maxy);*)
                    begin match out_1, out_2, !r with
                    | _, true, Some (minx, miny, maxx, maxy) ->
                        (*Printf.printf "We are asked to chop in the image (%f, %f, %f, %f)\n" minx miny maxx maxy;*)
                        if chop_image pdf ~helpers xobjnum !state.ctm (minx, miny, minx, maxy, maxx, maxy, maxx, miny) then [image_marker "/CPDF_CHOPPED_IMAGE"; op] else
                          begin Pdfe.log "Failed to chop image, removing whole image instead\n"; to_remove =| xobjnum; [image_marker "/CPDF_REMOVED_IMAGE"] end
                    | true, _, _ -> to_remove =| xobjnum; [image_marker "/CPDF_REMOVED_IMAGE"]
                    | false, _, _ -> [op]
                    end
              | Some (Pdf.Name "/Form") ->
                  let matrix = Pdf.parse_matrix pdf "/Matrix" xobj in
                  let minx, miny, maxx, maxy =
                    match Pdf.lookup_direct pdf "/BBox" xobj with
                    | Some x ->
                        begin try Pdf.parse_rectangle pdf x with _ -> (~-. max_float, ~-. max_float, max_float, max_float) end
                    | None -> 
                        (~-. max_float, ~-. max_float, max_float, max_float)
                  in
                    ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_q);
                    !state.ctm <- Pdftransform.matrix_compose !state.ctm matrix;
                    !state.pattern_base <- !state.ctm;
                    ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_re {Pdfops.rx = minx; ry = miny; rw = maxx -. minx; rh = maxy -. miny}));
                    ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_W));
                    ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_n));
                    let ops = process_form_xobject ~pdf ~f ~helpers ~stack ~state ~resources xobj in
                    begin match xobj with
                    | Pdf.Stream ({contents = (dict, _)} as r) ->
                       begin match Pdfops.stream_of_ops ops with
                       | Pdf.Stream {contents = (_, Pdf.Got bytes)} ->
                           (* The new data is uncompressed, so remove any filter, and set the new length. *)
                           let dict = fold_left Pdf.remove_dict_entry dict ["/Filter"; "/DecodeParms"] in
                             r := (Pdf.add_dict_entry dict "/Length" (Pdf.Integer (Pdfio.bytes_size bytes)), Pdf.Got bytes)
                       | _ -> assert false
                       end
                    | s -> Pdfe.log ("malformed stream" ^ Pdfwrite.string_of_pdf s)
                    end;
                    ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources Pdfops.Op_Q);
                    [op]
              | _ ->
                 (* Malformed, may as well remove. *)
                 []
              end
          | _ ->
              Pdfe.log "Unknown xobject - unable to process"; [op]
          end
      | None -> Pdfe.log "xobject not found"; [op]
      end
  | Pdfops.Op_MP s ->
      !state.marked_content_point <- Some (s, None);
      [op]
  | Pdfops.Op_DP (s, p) ->
      !state.marked_content_point <- Some (s, Some p);
      [op]
  | Pdfops.Op_BMC s ->
      !state.marked_content <- (s, None)::!state.marked_content;
      [op]
  | Pdfops.Op_BDC (s, p) ->
      !state.marked_content <- (s, Some p)::!state.marked_content;
      [op]
  | Pdfops.Op_EMC ->
      begin match !state.marked_content with
      | _::t -> !state.marked_content <- t
      | _ -> ()
      end;
      [op]
  | Pdfops.Op_BX ->
      [op]
  | Pdfops.Op_EX ->
      [op]
  | Pdfops.Op_Unknown _ ->
      [op]
  | Pdfops.Op_Comment _ ->
      [op]

(* Tiling patterns. When something is painted with a tiling pattern, we filter
   the pattern's content stream, like a form's. An object in it appears once
   in each tile, so it is taken to be hit if any of its copies within the
   painted area is. It is then removed from the pattern, so from every tile,
   and from every other use of the pattern, as for forms. Images in patterns
   are removed rather than chopped. *)
and paint_with_patterns ~pdf ~helpers ~f ~state ~fill ~stroke area =
  match area with
  | Some area when helpers.process_patterns ->
      let process = function
        | Pattern (ColouredTilingPattern t | UncolouredTilingPattern t) ->
            process_tiling_pattern ~pdf ~helpers ~f ~state t.tiling_objnum area
        | _ -> ()
      in
        if fill then process !state.colour_non_stroke;
        if stroke then process !state.colour_stroke
  | _ -> ()

(* Text painted with a pattern. We do not have the glyph's area, so use the
   clipping area. As for paths, this is done whether or not the text is removed. *)
and paint_text_with_patterns ~pdf ~helpers ~f ~state =
  if helpers.process_patterns then
    let mode = !state.text_state.rendering_mode in
      paint_with_patterns
        ~pdf ~helpers ~f ~state ~fill:(mem mode [0; 2; 4; 6]) ~stroke:(mem mode [1; 2; 5; 6])
        (clip_bbox !state.clipping_path)

and process_tiling_pattern ~pdf ~helpers ~f ~state objnum (aminx, amaxx, aminy, amaxy) =
  if not (Hashtbl.mem patterns_in_progress objnum) then
    match Pdf.lookup_obj pdf objnum with
    | Pdf.Stream ({contents = (dict, _)} as r) ->
        Hashtbl.add patterns_in_progress objnum ();
        Fun.protect ~finally:(fun () -> Hashtbl.remove patterns_in_progress objnum) (fun () ->
          let pctm = Pdftransform.matrix_compose !state.pattern_base (Pdf.parse_matrix pdf "/Matrix" dict) in
          let step name = match Pdf.lookup_direct pdf name dict with Some x -> fabs (Pdf.getnum pdf x) | None -> 0. in
          let xstep, ystep = step "/XStep", step "/YStep" in
          let resources = match Pdf.lookup_direct pdf "/Resources" dict with Some (Pdf.Dictionary _ as d) -> d | _ -> Pdf.Dictionary [] in
          (* Tile offsets in page space *)
          let ox, oy = Pdftransform.transform_matrix pctm (0., 0.) in
          let ux, uy = let x, y = Pdftransform.transform_matrix pctm (xstep, 0.) in (x -. ox, y -. oy) in
          let vx, vy = let x, y = Pdftransform.transform_matrix pctm (0., ystep) in (x -. ox, y -. oy) in
          (* Bounds, in pattern space, of points given in page space *)
          let inverse = Pdftransform.matrix_invert pctm in
          let pattern_bounds points =
            let points = map (Pdftransform.transform_matrix inverse) points in
              fold_left fmin max_float (map fst points), fold_left fmax (~-. max_float) (map fst points),
              fold_left fmin max_float (map snd points), fold_left fmax (~-. max_float) (map snd points)
          in
          let pminx, pmaxx, pminy, pmaxy = pattern_bounds [(aminx, aminy); (aminx, amaxy); (amaxx, amaxy); (amaxx, aminy)] in
          (* Tiles i whose copy of [lo, hi] meets [amin, amax] *)
          let tiles step lo hi amin amax =
            if step = 0. then [0] else
              let a, b = ceil ((amin -. hi) /. step), floor ((amax -. lo) /. step) in
                if b < a then [] else if b -. a > 1e6 then [max_int] else ilist (int_of_float a) (int_of_float b)
          in
          let hit = ref false in
          let f' c =
            let r =
              match c.content with
              | Clip -> f c
              | Image (_, true, _) -> false (* Never chop *)
              | _ ->
                  let Quad (x0, y0, x1, y1, x2, y2, x3, y3) = c.bounding_box in
                  let bminx, bmaxx, bminy, bmaxy = pattern_bounds [(x0, y0); (x1, y1); (x2, y2); (x3, y3)] in
                  let is = tiles xstep bminx bmaxx pminx pmaxx and js = tiles ystep bminy bmaxy pminy pmaxy in
                    if is = [max_int] || js = [max_int] || length is * length js > 100000 then
                      (* Too many copies: treat the object as being anywhere in the painted area. *)
                      f {c with bounding_box = Quad (aminx, aminy, aminx, amaxy, amaxx, amaxy, amaxx, aminy)}
                    else
                      List.exists
                        (fun i ->
                           List.exists
                             (fun j ->
                                let dx = float i *. ux +. float j *. vx and dy = float i *. uy +. float j *. vy in
                                  f {c with bounding_box = Quad (x0 +. dx, y0 +. dy, x1 +. dx, y1 +. dy, x2 +. dx, y2 +. dy, x3 +. dx, y3 +. dy)})
                             js)
                        is
            in
              if r then set hit;
              r
          in
          let pstate = initial_state (aminx, aminy, amaxx, amaxy) in
            pstate.ctm <- pctm;
            pstate.pattern_base <- pctm;
            (* Parse a copy, since parsing decodes the stream in place, and the pattern may not change. *)
            let ops = Pdfops.parse_operators pdf resources [Pdf.Stream (ref !r)] in
            let ops = flatten (map (process_op ~pdf ~helpers ~f:f' ~stack:(ref []) ~state:(ref pstate) ~resources) ops) in
              if !hit then
                (* Write back the pattern, uncompressed, without our removal markers, which are only needed for structure. *)
                let ops = lose (function Pdfops.Op_MP s | Pdfops.Op_DP (s, _) -> starts_with "/CPDF_" s | _ -> false) ops in
                  match Pdfops.stream_of_ops ops with
                  | Pdf.Stream {contents = (_, Pdf.Got bytes)} ->
                      let dict = fold_left Pdf.remove_dict_entry dict ["/Filter"; "/DecodeParms"] in
                        r := (Pdf.add_dict_entry dict "/Length" (Pdf.Integer (Pdfio.bytes_size bytes)), Pdf.Got bytes)
                  | _ -> assert false)
    | _ -> ()

and process_form_xobject ~pdf ~helpers ~f ~stack ~state ~resources obj =
  let content = [Pdf.direct pdf obj] in
    let pagedict =
      match Pdf.direct pdf resources with
      | Pdf.Dictionary rs -> rs
      | _ -> []
    in
    let xobjdict =
      match Pdf.direct pdf obj with
      | Pdf.Stream {contents = (dict, _)} ->
          begin match Pdf.lookup_direct pdf "/Resources" dict with
          | Some (Pdf.Dictionary rs) -> rs
          | _ -> []
          end
      | _ -> []
    in
      let total_resources = Pdf.Dictionary (mergedict pagedict xobjdict) in
        flatten
          (map
            (process_op ~pdf ~helpers ~f ~stack ~state ~resources:total_resources)
            (Pdfops.parse_operators pdf total_resources content))

and read_graphics_state_dictionary ~pdf ~helpers ~f ~stack ~state ~resources s =
  let extgstate_dict =
    match Pdf.lookup_chain pdf resources ["/ExtGState"; s] with
    | Some (Pdf.Dictionary _ as d) -> d
    | _ -> Pdf.Dictionary []
  in
  (* Entries which may be streams (functions, halftones) are kept as they are
     in the dictionary, normally indirect references, so that states can be
     compared. *)
  let immediate k = Pdf.lookup_immediate k extgstate_dict in
    begin match Pdf.lookup_direct pdf "/LW" extgstate_dict with
    | Some (Pdf.Real lw) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_w lw))
    | Some (Pdf.Integer lw) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_w (float_of_int lw)))
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/LC" extgstate_dict with
    | Some (Pdf.Integer lc) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_J lc))
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/LJ" extgstate_dict with
    | Some (Pdf.Integer lj) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_j lj))
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/ML" extgstate_dict with
    | Some (Pdf.Real ml) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_M ml))
    | Some (Pdf.Integer ml) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_M (float_of_int ml)))
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/D" extgstate_dict with
    | Some (Pdf.Array [a; phase]) ->
        let fs =
          try
            match Pdf.direct pdf a with | Pdf.Array a -> a | _ -> []
          with
            _ -> []
        in
          ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_d (map (Pdf.getnum pdf) fs, Pdf.getnum pdf phase)))
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/RI" extgstate_dict with
    | Some (Pdf.Name ri) -> ignore (process_op ~pdf ~helpers ~f ~stack ~state ~resources (Pdfops.Op_ri ri))
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/OP" extgstate_dict with
    | Some (Pdf.Boolean op) ->
        begin match Pdf.lookup_direct pdf "/op" extgstate_dict with
        | Some (Pdf.Boolean _) ->
            !state.overprint_stroke <- op
        | _ ->
            !state.overprint_stroke <- op;
            !state.overprint_non_stroke <- op
        end
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/op" extgstate_dict with
    | Some (Pdf.Boolean op) -> !state.overprint_non_stroke <- op
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/OPM" extgstate_dict with
    | Some (Pdf.Integer opm) -> !state.overprint_mode <- opm
    | _ -> ()
    end;
    (* Font. Sadly this code is essentially copied from Op_Tf (minus the
    caching). At some point think if this can be combined (and cached). But
    really we need to find or craft an example first. *)
    begin match Pdf.lookup_direct pdf "/Font" extgstate_dict with
    | Some (Pdf.Array [Pdf.Indirect font; size]) ->
        begin match Pdf.getnum_opt pdf size with
        | Some f -> !state.text_state.font_size <- f
        | None -> ()
        end;
        !state.text_state.font <- "__EXTGSTATE__" ^ string_of_int font;
        let font = Pdf.direct pdf (Pdf.Indirect font) in
        let fontobj = Pdftext.read_font pdf font in
        let font_data = make_font_data pdf font fontobj in
          !state.text_state.font_data <- font_data;
    | _ -> ()
    end;
    begin match immediate "/BG" with
    | Some bg -> !state.black_generation <- bg
    | _ -> ()
    end;
    begin match immediate "/BG2" with
    | Some bg2 -> !state.black_generation <- bg2
    | _ -> ()
    end;
    begin match immediate "/UCR" with
    | Some ucr -> !state.undercolour_removal <- ucr
    | _ -> ()
    end;
    begin match immediate "/UCR2" with
    | Some ucr2 -> !state.undercolour_removal <- ucr2
    | _ -> ()
    end;
    begin match immediate "/TR" with
    | Some tr -> !state.transfer <- tr
    | _ -> ()
    end;
    begin match immediate "/TR2" with
    | Some tr2 -> !state.transfer <- tr2
    | _ -> ()
    end;
    begin match immediate "/HT" with
    | Some ht -> !state.halftone <- ht
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/FL" extgstate_dict with
    | Some (Pdf.Real fl) -> !state.flatness <- fl
    | Some (Pdf.Integer fl) -> !state.flatness <- float_of_int fl
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/SM" extgstate_dict with
    | Some (Pdf.Real sm) -> !state.smoothness <- sm
    | Some (Pdf.Integer sm) -> !state.smoothness <- float_of_int sm
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/SA" extgstate_dict with
    | Some (Pdf.Boolean sa) -> !state.stroke_adjustment <- sa
    | _ -> ()
    end;
    begin match immediate "/BM" with
    | Some bm -> !state.blend_mode <- bm
    | _ -> ()
    end;
    begin match immediate "/SMask" with
    | Some smask ->
        (* A soft mask is fixed in place by the CTM in force at the time. *)
        !state.soft_mask <- smask;
        !state.soft_mask_ctm <- (if smask = Pdf.Name "/None" then Pdftransform.i_matrix else !state.ctm)
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/CA" extgstate_dict with
    | Some (Pdf.Real ca) -> !state.alpha_constant_stroke <- ca
    | Some (Pdf.Integer ca) -> !state.alpha_constant_stroke <- float_of_int ca
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/ca" extgstate_dict with
    | Some (Pdf.Real ca) -> !state.alpha_constant_non_stroke <- ca
    | Some (Pdf.Integer ca) -> !state.alpha_constant_non_stroke <- float_of_int ca
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/AIS" extgstate_dict with
    | Some (Pdf.Boolean ais) -> !state.alpha_source <- ais
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/TK" extgstate_dict with
    | Some (Pdf.Boolean tk) -> !state.text_state.knockout <- tk
    | _ -> ()
    end;
    begin match Pdf.lookup_direct pdf "/UseBlackPtComp" extgstate_dict with
    | Some (Pdf.Name bpc) -> !state.black_point_compensation <- bpc
    | _ -> ()
    end;
    begin match immediate "/HTO" with
    | Some hto -> !state.halftone_origin <- hto
    | _ -> ()
    end

(* We can't have inherited resources when dealing with removal of unused XObjects, so we have to preprocess like this. *)
let pagetree_make_explicit pdf =
  let pages = Pdfpage.pages_of_pagetree pdf in
    Pdfpage.change_pages true pdf pages

(* We have collected the objnums of images to remove. We remove a) the objects
   and b) any dictionary entry in the file which references the object. *)
let postprocess_remove_unused_images pdf l =
  (*if l <> [] then begin flprint "postprocess_remove_unused_images\n"; iter (Printf.printf "%i ") l; flprint "\n"; end;*)
  let h = hashset_of_list l in
  let remove_entry = lose (function (k, Pdf.Indirect i) -> Hashtbl.mem h i | _ -> false) in
  let rec remove_reference_single_object = function
  | (Pdf.Dictionary d) -> Pdf.recurse_dict remove_reference_single_object (remove_entry d)
  | (Pdf.Stream {contents = (Pdf.Dictionary dict, data)}) ->
      Pdf.Stream {contents = (Pdf.recurse_dict remove_reference_single_object (remove_entry dict), data)}
  | Pdf.Array a -> Pdf.recurse_array remove_reference_single_object a
  | x -> x
  in
    Pdf.objselfmap remove_reference_single_object pdf;
    iter (Pdf.removeobj pdf) l

(* Filter page content, given a predicate on page content. *)
let filter ~pdf ~helpers ~f ~mediabox ~resources ~ops =
  to_remove := [];
  let stack = ref [] in
  let state = ref (initial_state mediabox) in
  let ops = flatten (map (process_op ~pdf ~helpers ~f ~stack ~state ~resources) ops) in
    if !to_remove <> [] then postprocess_remove_unused_images pdf (setify !to_remove);
    ops

let rec postprocess_remove_empty_path_ops_inner a ops =
  match
    cleavewhile
      (function Pdfops.Op_m _ | Pdfops.Op_l _ | Pdfops.Op_c _ | Pdfops.Op_v _ | Pdfops.Op_y _ | Pdfops.Op_h | Pdfops.Op_re _  -> true | _ -> false)
      ops
  with
  | ([], []) -> rev a
  | ([], r) -> postprocess_remove_empty_path_ops_inner (hd r::a) (tl r)
  | (_, Pdfops.Op_n::r) -> postprocess_remove_empty_path_ops_inner a r
  | (pathops, l) -> postprocess_remove_empty_path_ops_inner (rev pathops @ a) l

let postprocess_remove_empty_path_ops =
  postprocess_remove_empty_path_ops_inner []

(* A text section may be removed if it contains only empty (or only
   coordinate-moving) Tj/TJ elements, Td, and Tm operators. None of the effects
   of the Tj/TJs can outlive the text section.  If a text section has no
   substantive Tj/Tj elements, but cannot be removed, it may still be stripped
   of all Td, Tm, Tj, TJ elements. *)
let only_TdTmTjTJ = function
  | Pdfops.Op_Td _ | Op_Tm _ | Op_Tj _ | Op_TJ _ -> true | _ -> false

(* Contains more than just empty Tj/TJs. *)
let substantive =
  List.exists
    (function
     | Pdfops.Op_Tj x when String.length x > 0 -> true
     | Op_TJ tjs when List.exists (function Pdf.String "" -> false | Pdf.String _ -> true | _ -> false) (Pdfops.tj_to_list tjs) -> true
     | _ -> false)

(* Contains only empty Tj/TJ elements and Td and Tm. *)
let deleteable ops =
  not (substantive ops) && List.for_all only_TdTmTjTJ ops

let strip ops =
  if substantive ops then ops else
    lose only_TdTmTjTJ ops

let rec postprocess_text_sections_inner a = function
  | Pdfops.Op_BT::t ->
      let ops, rest = cleavewhile (neq Pdfops.Op_ET) t in
        if deleteable ops
          then postprocess_text_sections_inner a (if rest = [] then [] else tl rest)
          else postprocess_text_sections_inner (rev (Pdfops.Op_BT::strip ops @ [Pdfops.Op_ET]) @ a) (if rest = [] then [] else tl rest)
  | h::t -> postprocess_text_sections_inner (h::a) t
  | [] -> rev a

let postprocess_text_sections =
  postprocess_text_sections_inner []

(* We run process_op over each op, losing any operation which doesn't alter the state.
   This is used, for example, to clean up redacted paths. And, of course, for efficiency. *)
(* - The problem here (and elsewhere) is that Form Xobjects are treated differently, rather than recursively using 'filter'. We should have filter take a copy of itself to call itself? For example, in 'compress' Form Xobjects would not be compressed....*)
(* - Other kinds of compression are available - for example this does not compress 'm l l l l S' into 're S'. See also the PDF 1.0 spec for additional ideas. *)
(* The graphics state parameter dictionary entries which read_graphics_state_dictionary tracks. *)
let tracked_extgstate_keys =
  ["/Type"; "/LW"; "/LC"; "/LJ"; "/ML"; "/D"; "/RI"; "/OP"; "/op"; "/OPM"; "/Font"; "/BG"; "/BG2";
   "/UCR"; "/UCR2"; "/TR"; "/TR2"; "/HT"; "/HTO"; "/FL"; "/SM"; "/SA"; "/BM"; "/SMask"; "/CA"; "/ca";
   "/AIS"; "/TK"; "/UseBlackPtComp"]

(* Boolean graphics state parameters, which [unknown_state] cannot make unknown. *)
let boolean_extgstate_keys = ["/SA"; "/OP"; "/op"; "/AIS"; "/TK"]

let compress ?(unknown_start = false) ~pdf ~mediabox ~resources ~ops () =
  let text_moves = ref 0 in
  let stack = ref [] in
  let state = ref ((if unknown_start then unknown_state else initial_state) mediabox) in
  let opsout = ref [] in
    iter
      (fun op ->
         let effective_op = function
         | Pdfops.Op_Do _ | Op_sh _ | InlineImage _ | Op_MP _ | Op_DP _ | Op_BMC _ | Op_BDC _ | Op_EMC | Op_BX | Op_EX | Op_Unknown _ -> true
         (* Text which shows any glyph is always kept: a glyph may leave the
            state unchanged, for example if it has zero width, or a TJ
            adjustment cancels its width. *)
         | Op_Tj s | Op_' s | Op_'' (_, _, s) -> s <> ""
         | Op_TJ tj -> List.exists (function Pdf.String s -> s <> "" | _ -> false) (Pdfops.tj_to_list tj)
         (* A graphics state dictionary with any entry we do not track is kept.
            So is one we cannot find: it may be in resources we were not given,
            for example ones inherited from the page tree. *)
         | Op_gs name ->
             begin match Pdf.lookup_chain pdf resources ["/ExtGState"; name] with
             | Some (Pdf.Dictionary d) ->
                 List.exists
                   (fun (k, _) -> not (List.mem k tracked_extgstate_keys) || (unknown_start && List.mem k boolean_extgstate_keys))
                   d
             | _ -> true
             end
         (* Likewise, a named colour space we cannot find is kept. *)
         | Op_cs name | Op_CS name ->
             not (List.mem name ["/DeviceGray"; "/DeviceRGB"; "/DeviceCMYK"; "/Pattern"])
             && Pdf.lookup_chain pdf resources ["/ColorSpace"; name] = None
         | _ -> false
         in
         let old_state = copystate !state in
         let stack_length = length !stack in
           (* Do is always kept, and cannot change our state, since an XObject
              is drawn inside q/Q. It is not passed to process_op, which would
              rewrite a Form XObject's stream in place. *)
           (* Text is handled here rather than by process_op, which reads the
              font at each Tf, and works out every glyph's position, to find
              how far text moves the current point. Text which shows glyphs is
              always kept, so we need only know that it may have moved the
              current point: for that, it is given a text matrix no other
              operator can produce. *)
           let moved () =
             incr text_moves;
             !state.text_state.t_m <- {Pdftransform.i_matrix with Pdftransform.e = unknown_value *. float_of_int !text_moves}
           in
           let shows s = s <> "" in
           let text_op = function
             | Pdfops.Op_Tj s -> if shows s then moved ()
             | Pdfops.Op_TJ tj ->
                 if List.exists (function Pdf.String s -> shows s | Pdf.Real k -> k <> 0. | _ -> false) (Pdfops.tj_to_list tj)
                   then moved ()
             | _ -> ()
           in
           let process op = ignore (process_op ~pdf ~helpers:empty_helpers ~f:(fun _ -> false) ~stack ~state ~resources op) in
           begin match op with
           | Pdfops.Op_Do _ -> ()
           | Pdfops.Op_Tf (name, size) ->
               !state.text_state.font <- name;
               !state.text_state.font_size <- size
           | Pdfops.Op_Tj _ | Pdfops.Op_TJ _ -> text_op op
           | Pdfops.Op_' s -> process Pdfops.Op_T'; text_op (Pdfops.Op_Tj s)
           | Pdfops.Op_'' (aw, ac, s) ->
               iter process [Pdfops.Op_Tw aw; Pdfops.Op_Tc ac; Pdfops.Op_T'];
               text_op (Pdfops.Op_Tj s)
           | _ ->
               ignore
                 (process_op
                    ~pdf
                    ~helpers:empty_helpers
                    ~f:(fun _ -> false)
                    ~stack
                    ~state
                    ~resources
                    op)
           end;
           if compare_state !state old_state <> 0 || stack_length <> length !stack || effective_op op then opsout := op::!opsout)
      ops;
    (rev !opsout)

(* Export page content to JSON. One day this will be round-trippable. *)
let json_of_fpoint (x, y) =
  `Assoc [("x", `Float x); ("y", `Float y)]

let json_of_segment = function
  | Straight (a, b) -> `Assoc [("line", `List [json_of_fpoint a; json_of_fpoint b])]
  | Bezier (a, b, c, d) -> `Assoc [("bezier", `List [json_of_fpoint a; json_of_fpoint b; json_of_fpoint c; json_of_fpoint d])]

let json_of_subpath (_, closure, segments) =
  `Assoc [("closed", `Bool (closure = Closed));
          ("segments", `List (map json_of_segment segments))]

let json_of_path {filled; stroked; path = (winding, subpaths)} =
  `Assoc [("winding", `String ((function EvenOdd -> "even-odd" | NonZero -> "non-zero") winding));
          ("subpaths", `List (map json_of_subpath subpaths));
          ("stroked", `Bool stroked);
          ("filled", `Bool filled)]

let json_of_inline_image (dict, data) = `Null

let json_of_state_glyph state =
  `Assoc [("rendering mode", `Int state.text_state.rendering_mode);
          ("knockout", `Bool state.text_state.knockout);
          ("font", `String state.text_state.font);
          ("font size", `Float state.text_state.font_size);
          ("clipping path", `List (map json_of_path (map (function path -> {filled = false; stroked = false; path}) state.clipping_path)))]

let json_of_state_inline_image state =
  `Assoc [("clipping path", `List (map json_of_path (map (function path -> {filled = false; stroked = false; path}) state.clipping_path)))]

let json_of_state_image state =
  `Assoc [("clipping path", `List (map json_of_path (map (function path -> {filled = false; stroked = false; path}) state.clipping_path)))]

let json_of_colourspace = function
  | Pdfspace.DeviceGray -> `String "DeviceGray"
  | DeviceRGB -> `String "DeviceRGB"
  | DeviceCMYK -> `String "DeviceCMYK"
  | CalGray _ -> `String "CalGray"
  | CalRGB _ -> `String "CalRGB"
  | Lab _ -> `String "Lab"
  | ICCBased _ -> `String "ICCBased"
  | Indexed _ -> `String "Indexed"
  | Pattern -> `String "Pattern"
  | PatternWithBaseColourspace _ -> `String "PatternWithBaseColourspace"
  | Separation _ -> `String "Separation"
  | DeviceN _ -> `String "DeviceN"

let json_of_colvals = function
  | Floats fl -> `List (map (fun x -> `Float x) fl)
  | Named (s, fl) -> `List (`String s::map (fun x -> `Float x) fl)
  | Pattern _ -> `String "pattern"

let json_of_state_path state =
  `Assoc [("clipping path", `List (map json_of_path (map (function path -> {filled = false; stroked = false; path}) state.clipping_path)));
          ("colourspace stroke", json_of_colourspace state.colourspace_stroke);
          ("colourspace non stroke", json_of_colourspace state.colourspace_non_stroke);
          ("colour stroke", json_of_colvals state.colour_stroke);
          ("colour non stroke", json_of_colvals state.colour_non_stroke);
          ("line width", `Float state.line_width);
          ("line cap", `Int state.line_cap);
          ("line join", `Int state.line_join);
          ("dash pattern",
             let arr, phase = state.dash_pattern in
               `Assoc [("array", `List (map (fun x -> `Float x) arr));
                       ("phase", `Float phase)]
          );
          ("rendering intent", `String state.rendering_intent)]

let json_of_state_shading state =
  `Assoc [("clipping path", `List (map json_of_path (map (function path -> {filled = false; stroked = false; path}) state.clipping_path)))]

let json_of_state state = function
  | Glyph _ -> json_of_state_glyph state
  | InlineImage _ -> json_of_state_inline_image state
  | Image _ -> json_of_state_image state
  | Path _ -> json_of_state_path state
  | Shading _ -> json_of_state_shading state
  | Clip -> assert false (* Clipping path is part of the state. It exists in the content type only because we use it for -show-bboxes. *)

let json_of_object state = function
  | Glyph charcode ->
      let bytes =
        match state.text_state.font_data.fontobj with
        | Pdftext.CIDKeyedFont _ -> implode [char_of_int (charcode lsr 8); char_of_int (charcode land 0xFF)]
        | _ -> string_of_char (char_of_int charcode)
      in
        `Assoc
          [("obj", `String "glyph");
           ("charcode", `Int charcode);
           ("bytes", `String bytes);
           ("text", `String (Pdftext.utf8_of_codepoints (Pdftext.codepoints_of_text (unopt state.text_state.font_data.text_extractor) bytes)))]
  | InlineImage (dict, data) -> `Assoc [("obj", `String "inline image"); ("inline image", json_of_inline_image (dict, data))]
  | Image (i, _, _) -> `Assoc [("obj", `String "image"); ("image", `String i)]
  | Path p -> `Assoc [("obj", `String "path"); ("path", json_of_path p)]
  | Shading s -> `Assoc [("obj", `String "shading"); ("shading", `String s)]
  | Clip -> assert false (* Clipping path is part of the state. It exists in the content type only because we use it for -show-bboxes. *)

let to_json ~pdf ~mediabox ~resources ?(graphics=true) ?(text=true) ?(images=true) ops =
  let jsons = ref [] in
  let including = function
    | Clip -> false
    | Glyph _ -> text
    | InlineImage (_, _) | Image _ -> images
    | Path _ | Shading _ -> graphics
  in
  let f {state; content; bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} =
    if including content then
      jsons =|
        `Assoc ([("object", json_of_object state content);
                 ("state", json_of_state state content);
                 ("bbox", `List [`Float x0; `Float y0; `Float x1; `Float y1; `Float x2; `Float y2; `Float x3; `Float y3])]);
    true
  in
    ignore (filter ~pdf ~helpers:empty_helpers ~f ~mediabox ~resources ~ops);
    `List (rev !jsons)

let charcodes_of_string s = function
    Pdftext.StandardFont _ | Pdftext.SimpleFont _ -> map int_of_char (explode s)
  | Pdftext.CIDKeyedFont _ ->
      try map (fun (a, b) -> int_of_char a lsl 8 lor int_of_char b) (pairs_of_list (explode s)) with Invalid_argument _ -> []

(* A very simple text extractor just for testing the text extraction we will need for -page-content and proof files. *)
let test_extract_text pdf range ch =
  let codepoints = ref [] in
    iter2
      (fun page pnum ->
         codepoints := [int_of_char '\n']::!codepoints;
         let f = function
           | {content = Glyph charcode; state} ->
               let bytes =
                 match state.text_state.font_data.fontobj with
                 | Pdftext.CIDKeyedFont _ -> implode [char_of_int (charcode lsr 8); char_of_int (charcode land 0xFF)]
                 | _ -> string_of_char (char_of_int charcode)
               in
               codepoints := Pdftext.codepoints_of_text (unopt state.text_state.font_data.text_extractor) bytes::!codepoints;
               true
           | _ -> true
         in
           if mem pnum range then
             ignore
               (filter
                  ~pdf
                  ~helpers:empty_helpers
                  ~f
                  ~mediabox:(Pdf.parse_rectangle pdf page.Pdfpage.mediabox)
                  ~resources:page.Pdfpage.resources
                  ~ops:(Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content)))
      (Pdfpage.pages_of_pagetree pdf)
      (ilist 1 (Pdfpage.endpage pdf));
      let utf8 = Pdftext.utf8_of_codepoints (flatten (rev !codepoints)) in
        output_string ch utf8;
        close_out ch
