(* Determine which pages contain transparency, by the method of ISO 32000-2
Annex Q. The annex says that a graphics state parameter, pattern or font counts
only when something is painted whilst it is in force, so we must follow the
content, rather than just look through the resources. We depart from the annex
in one way: it says any /ca or /CA less than one counts, but we count /ca only
when something is filled, and /CA only when something is stroked. *)
open Pdfutil

exception Transparent

(* The parts of the graphics state we need. Patterns and fonts are objects, not
names, since a form inherits them from content with different resources. *)
type state =
  {smask : bool;
   ca : bool; (* /ca is less than one *)
   ca_stroke : bool; (* /CA is less than one *)
   blend : bool; (* Blend mode is not /Normal *)
   pattern : Pdf.pdfobject option;
   pattern_stroke : Pdf.pdfobject option;
   font : Pdf.pdfobject option;
   text_mode : int}

let initial_state =
  {smask = false; ca = false; ca_stroke = false; blend = false;
   pattern = None; pattern_stroke = None; font = None; text_mode = 0}

(* Look up a resource, without following a final indirect reference. *)
let find_resource pdf resources kind name =
  match Pdf.lookup_direct pdf kind resources with
  | Some (Pdf.Dictionary d) -> lookup name d
  | _ -> None

let blend_modes =
  ["/Normal"; "/Compatible"; "/Multiply"; "/Screen"; "/Overlay"; "/Darken";
   "/Lighten"; "/ColorDodge"; "/ColorBurn"; "/HardLight"; "/SoftLight";
   "/Difference"; "/Exclusion"; "/Hue"; "/Saturation"; "/Color"; "/Luminosity"]

(* /Compatible is the same as /Normal. The first known blend mode in an array is
used, or /Normal if there is none. *)
let is_blended pdf obj =
  let blended n = n <> "/Normal" && n <> "/Compatible" in
    match Pdf.direct pdf obj with
    | Pdf.Name n -> blended n
    | Pdf.Array a ->
        let names = option_map (fun x -> match Pdf.direct pdf x with Pdf.Name n -> Some n | _ -> None) a in
          begin match keep (fun n -> mem n blend_modes) names with
          | n::_ -> blended n
          | [] -> false
          end
    | _ -> false

(* Alter the state by a graphics state parameter dictionary. Entries which are
absent or malformed leave the state alone. *)
let apply_extgstate pdf state gs =
  let alpha key current =
    match Pdf.lookup_direct pdf key gs with
    | Some (Pdf.Integer i) -> i < 1
    | Some (Pdf.Real r) -> r < 1.
    | _ -> current
  in
    {state with
       smask =
         begin match Pdf.lookup_direct pdf "/SMask" gs with
         | Some (Pdf.Dictionary _) -> true
         | Some (Pdf.Name _) -> false
         | _ -> state.smask
         end;
       ca = alpha "/ca" state.ca;
       ca_stroke = alpha "/CA" state.ca_stroke;
       blend =
         begin match Pdf.lookup_direct pdf "/BM" gs with
         | Some bm -> is_blended pdf bm
         | None -> state.blend
         end;
       font =
         begin match Pdf.lookup_direct pdf "/Font" gs with
         | Some (Pdf.Array (font::_)) -> Some font
         | _ -> state.font
         end}

(* Raise [Transparent] if [f ()] does, but call it only once for each key. An
item is marked clean before we begin, so one which wrongly contains itself does
not loop, and as transparent if we find that it is. *)
let once seen key f =
  match Hashtbl.find_opt seen key with
  | Some true -> raise Transparent
  | Some false -> ()
  | None ->
      Hashtbl.replace seen key false;
      try f () with Transparent -> Hashtbl.replace seen key true; raise Transparent

(* Q.2. Anything painted is checked against the graphics state. What is painted by
a form or Type 3 glyph is known only from its content, which inherits /ca and
/CA, so there we have neither [fill] nor [stroke]. *)
let rec check_content pdf seen resources state content =
  let state = ref state in
  let stack = ref [] in
  let painted ~fill ~stroke =
    if !state.smask || !state.blend || fill && !state.ca || stroke && !state.ca_stroke then raise Transparent;
    let check_pattern = function
      | Some p when Pdf.lookup_direct pdf "/PatternType" p = Some (Pdf.Integer 1) ->
          check_form pdf seen resources initial_state p
      | _ -> ()
    in
      check_pattern !state.pattern;
      check_pattern !state.pattern_stroke
  in
  let text () =
    match !state.font with
    | Some font when Pdf.lookup_direct pdf "/Subtype" font = Some (Pdf.Name "/Type3") ->
        painted ~fill:false ~stroke:false;
        check_type3_font pdf seen resources !state font
    | _ ->
        (* Modes 3 and 7 neither fill nor stroke. *)
        let mode = !state.text_mode in
          painted ~fill:(mem mode [0; 2; 4; 6]) ~stroke:(mem mode [1; 2; 5; 6])
  in
    iter
      (function
       | Pdfops.Op_q -> stack := !state::!stack
       | Pdfops.Op_Q ->
           begin match !stack with
           | h::t -> state := h; stack := t
           | [] -> ()
           end
       | Pdfops.Op_gs name ->
           begin match find_resource pdf resources "/ExtGState" name with
           | Some gs -> state := apply_extgstate pdf !state gs
           | None -> ()
           end
       | Pdfops.Op_Tf (name, _) ->
           state := {!state with font = find_resource pdf resources "/Font" name}
       | Pdfops.Op_Tr mode ->
           state := {!state with text_mode = mode}
       | Pdfops.Op_scnName (name, _) ->
           state := {!state with pattern = find_resource pdf resources "/Pattern" name}
       | Pdfops.Op_SCNName (name, _) ->
           state := {!state with pattern_stroke = find_resource pdf resources "/Pattern" name}
       | Pdfops.(Op_cs _ | Op_sc _ | Op_scn _ | Op_g _ | Op_rg _ | Op_k _) ->
           state := {!state with pattern = None}
       | Pdfops.(Op_CS _ | Op_SC _ | Op_SCN _ | Op_G _ | Op_RG _ | Op_K _) ->
           state := {!state with pattern_stroke = None}
       | Pdfops.(Op_S | Op_s) ->
           painted ~fill:false ~stroke:true
       | Pdfops.(Op_B | Op_B' | Op_b | Op_b') ->
           painted ~fill:true ~stroke:true
       | Pdfops.(Op_f | Op_F | Op_f' | Op_sh _ | InlineImage _) ->
           painted ~fill:true ~stroke:false
       | Pdfops.(Op_Tj _ | Op_TJ _ | Op_' _ | Op_'' _) ->
           text ()
       | Pdfops.Op_Do name ->
           begin match find_resource pdf resources "/XObject" name with
           | Some xobj ->
               begin match Pdf.lookup_direct pdf "/Subtype" xobj with
               | Some (Pdf.Name "/Form") ->
                   painted ~fill:false ~stroke:false;
                   check_form pdf seen resources !state xobj
               | Some (Pdf.Name "/Image") ->
                   painted ~fill:true ~stroke:false;
                   check_image pdf xobj
               | _ -> ()
               end
           | None -> ()
           end
       | _ -> ())
      (Pdfops.parse_operators pdf resources content)

(* Q.3. Also used for tiling patterns, Type 3 glyphs and annotation appearances.
If there are no resources, those of the parent are used. What we find may depend
on these, and on the state inherited. *)
and check_form pdf seen parent_resources state form =
  match Pdf.direct pdf form with
  | Pdf.Stream _ as stream ->
      let own_resources = Pdf.lookup_direct pdf "/Resources" stream in
      let inherited = if own_resources = None then parent_resources else Pdf.Null in
        once seen (form, state, inherited)
          (fun () ->
             begin match Pdf.lookup_direct pdf "/Group" stream with
             | Some group when Pdf.lookup_direct pdf "/S" group = Some (Pdf.Name "/Transparency") ->
                 raise Transparent
             | _ -> ()
             end;
             let resources = match own_resources with Some r -> r | None -> parent_resources in
               check_content pdf seen resources state [form])
  | _ -> ()

(* Q.4 *)
and check_image pdf image =
  begin match Pdf.lookup_direct pdf "/SMask" image with
  | Some (Pdf.Stream _) -> raise Transparent
  | _ -> ()
  end;
  match Pdf.lookup_direct pdf "/SMaskInData" image with
  | Some (Pdf.Integer i) when i > 0 -> raise Transparent
  | _ -> ()

(* Q.5. All the glyphs of a Type 3 font are checked, not just those shown. *)
and check_type3_font pdf seen parent_resources state font =
  let state = {initial_state with ca = state.ca; ca_stroke = state.ca_stroke} in
  let own_resources = Pdf.lookup_direct pdf "/Resources" font in
  let inherited = if own_resources = None then parent_resources else Pdf.Null in
    once seen (font, state, inherited)
      (fun () ->
         let resources = match own_resources with Some r -> r | None -> parent_resources in
           match Pdf.lookup_direct pdf "/CharProcs" font with
           | Some (Pdf.Dictionary procs) ->
               iter (fun (_, proc) -> check_form pdf seen resources state proc) procs
           | _ -> ())

(* All the appearance streams of an annotation: each of /N, /R and /D is a
stream, or a dictionary of them. *)
let check_annotation pdf seen annot =
  match Pdf.lookup_direct pdf "/AP" annot with
  | Some (Pdf.Dictionary appearances) ->
      let check = check_form pdf seen (Pdf.Dictionary []) initial_state in
        iter
          (fun (_, appearance) ->
             match Pdf.direct pdf appearance with
             | Pdf.Dictionary states -> iter (fun (_, s) -> check s) states
             | _ -> check appearance)
          appearances
  | _ -> ()

let page_has_transparency pdf seen page =
  try
    check_content pdf seen page.Pdfpage.resources initial_state page.Pdfpage.content;
    begin match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
    | Some (Pdf.Array annots) -> iter (check_annotation pdf seen) annots
    | _ -> ()
    end;
    false
  with
    Transparent -> true

let pages_with_transparency pdf range =
  let seen = null_hash () in
    option_map
      (fun x -> x)
      (Cpdfpage.map_pages
         (fun pnum page -> if page_has_transparency pdf seen page then Some pnum else None)
         pdf range)
