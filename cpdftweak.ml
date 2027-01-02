open Pdfutil
open Pdfio
open Cpdferror

(* Blacken text *)

(*
    Algorithm: Change
     BT
     <ops>
    ET
 
    ...to...
 
    BT
    Op_g 0.
    <ops minus any color, shading or gs operators>
    ET
    <ops minus any text positioning or text rendering ones>
*)
let blacktext_ops colour pdf resources content =
  let not_text = function
    | Pdfops.Op_Tj _ | Pdfops.Op_TJ _
    | Pdfops.Op_' _ | Pdfops.Op_'' (_, _, _)
    | Pdfops.Op_Td _ | Pdfops.Op_TD _
    | Pdfops.Op_Tm _ | Pdfops.Op_T'
    | Pdfops.Op_Tc _
    | Pdfops.Op_Tw _
    | Pdfops.Op_Tz _
    | Pdfops.Op_TL _
    | Pdfops.Op_Tf (_, _)
    | Pdfops.Op_Tr _
    | Pdfops.Op_Ts _ -> false
    | _ -> true
  in let textlevel = ref 0
  in let removed = ref []
  in let operators =
    Pdfops.parse_operators pdf resources content
  in
    let rec remove_colourops prev = function
      | [] -> rev prev
      | Pdfops.Op_BT::more ->
          incr textlevel;
          remove_colourops
            (Cpdfutil.colour_op colour::Pdfops.Op_BT::prev)
            more
      | Pdfops.Op_ET::more ->
          decr textlevel;
          let prev' = !removed @ Pdfops.Op_ET::prev in
            removed := [];
            remove_colourops prev' more
      | (Pdfops.Op_G _
         | Pdfops.Op_g _ 
         | Pdfops.Op_RG _
         | Pdfops.Op_rg _
         | Pdfops.Op_k _
         | Pdfops.Op_K _
         | Pdfops.Op_SCN _
         | Pdfops.Op_SC _
         | Pdfops.Op_scn _
         | Pdfops.Op_sc _
         | Pdfops.Op_SCNName (_, _)
         | Pdfops.Op_scnName (_, _)
         | Pdfops.Op_CS _
         | Pdfops.Op_cs _
         | Pdfops.Op_sh _
         | Pdfops.Op_gs _)
        as op::more ->
          if !textlevel > 0
            then
              begin
                removed =| op;
                remove_colourops prev more
              end
            else remove_colourops (op::prev) more
      | op::more ->
          if !textlevel > 0 && not_text op then removed =| op;
          remove_colourops (op::prev) more
    in
      let operators' = remove_colourops [] operators in
        [Pdfops.stream_of_ops operators']

(* Blacken a form xobject, writing it to the same object. *)

let blacktext c range pdf =
  let blacktext_page _ page =
    let content' =
      blacktext_ops c pdf page.Pdfpage.resources page.Pdfpage.content
    in
      Pdfpage.process_xobjects pdf page (blacktext_ops c);
      {page with Pdfpage.content = content'}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub blacktext_page) pdf range

(* Blacken lines. FIXME Why doesn't this do xobjects like the other two? *)
let blacklines_ops c pdf resources content =
  let rec blacken_strokeops prev = function
    | [] -> rev prev
    | Pdfops.Op_CS _::t ->
        blacken_strokeops (Pdfops.Op_CS "/DeviceRGB"::prev) t
    | (Pdfops.Op_SC _ | Pdfops.Op_SCN _ | Pdfops.Op_SCNName _ | Pdfops.Op_G _
       | Pdfops.Op_RG _ | Pdfops.Op_K _)::t ->
           blacken_strokeops (Cpdfutil.colour_op_stroke c::prev) t
    | h::t -> blacken_strokeops (h::prev) t
  and operators =
    Pdfops.parse_operators pdf resources content
  in
    let operators' = blacken_strokeops [] operators in
      [Pdfops.stream_of_ops operators']

let blacklines c range pdf =
  let blacklines_page _ page =
    let content' =
      blacklines_ops c pdf page.Pdfpage.resources page.Pdfpage.content
    in
      Pdfpage.process_xobjects pdf page (blacklines_ops c);
      {page with Pdfpage.content = content'}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub blacklines_page) pdf range

(* Blacken Fills *)
let blackfills_ops c pdf resources content =
  let rec blacken_fillops prev = function
    | [] -> rev prev
    | Pdfops.Op_cs _::t ->
        blacken_fillops (Pdfops.Op_cs "/DeviceRGB"::prev) t
    | (Pdfops.Op_sc _ | Pdfops.Op_scn _ | Pdfops.Op_scnName _ | Pdfops.Op_g _
       | Pdfops.Op_rg _ | Pdfops.Op_k _)::t ->
           blacken_fillops (Cpdfutil.colour_op c::prev) t
    | h::t -> blacken_fillops (h::prev) t
  and operators =
    Pdfops.parse_operators pdf resources content
  in
    let operators' = blacken_fillops [] operators in
      [Pdfops.stream_of_ops operators']

let blackfills c range pdf =
  let blackfills_page _ page =
    let content' =
      blackfills_ops c pdf page.Pdfpage.resources page.Pdfpage.content
    in
      Pdfpage.process_xobjects pdf page (blackfills_ops c);
      {page with Pdfpage.content = content'}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub blackfills_page) pdf range

let reveal_hidden_text range pdf =
  let reveal_hidden_text_ops pdf resources content =
    let operators = Pdfops.parse_operators pdf resources content in
    let operators' = lose (function Pdfops.Op_Tr _ -> true | _ -> false) operators in
      [Pdfops.stream_of_ops operators']
  in
  let reveal_hidden_text_page _ page =
    let content' =
      reveal_hidden_text_ops pdf page.Pdfpage.resources page.Pdfpage.content
    in
      Pdfpage.process_xobjects pdf page reveal_hidden_text_ops;
      {page with Pdfpage.content = content'}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub reveal_hidden_text_page) pdf range

(* Set a minimum line width to avoid dropout, or, if width is negative, a
   maximum. Lines inside Form XObjects are processed too.

   A Form XObject may be drawn more than once, at different scales, but its
   content can only be rewritten one way. So a first pass finds every scale
   each form is drawn at, and its content is rewritten for the worst case: the
   smallest scale when setting a minimum, the largest when setting a maximum.
   The promise of the operation then holds wherever the form is drawn.

   A form which strokes before setting a width inherits the width from where
   it is drawn. So, where needed, we set the width at each place the form is
   drawn, by wrapping the Do operator as q <w> Do Q. *)
let thinlines range width pdf =
  let comparison, width, worst =
    if width < 0. then ( <= ), ~-.width, fmax else ( >= ), width, fmin
  in
  (* The factor by which line widths are scaled by a matrix. Unaffected by
     rotation or reflection. *)
  let scale_of m = sqrt (fabs (m.Pdftransform.a *. m.Pdftransform.d -. m.Pdftransform.b *. m.Pdftransform.c)) in
  (* The line width to use in place of w, when drawn at the given scale. *)
  let adjust scale w =
    if scale = 0. || Float.is_nan scale then w else
      let width' = width /. scale in
        if comparison w width' then w else width'
  in
  let gs_line_width resources name =
    match Pdf.lookup_direct pdf "/ExtGState" resources with
    | None -> None
    | Some d ->
        match Pdf.lookup_direct pdf name d with
        | None -> None
        | Some g ->
            match Pdf.lookup_direct pdf "/LW" g with
            | Some s -> (try Some (Pdf.getnum pdf s) with _ -> None)
            | None -> None
  in
  (* Object number, matrix and resources of a form drawn by name. A form with
     no resources of its own uses those of the stream which draws it. *)
  let form_of_name resources name =
    match Pdf.lookup_direct pdf "/XObject" resources with
    | None -> None
    | Some xobjects ->
        match Pdf.find_indirect name xobjects with
        | None -> None
        | Some i ->
            let xobj = Pdf.lookup_obj pdf i in
              match Pdf.lookup_direct pdf "/Subtype" xobj with
              | Some (Pdf.Name "/Form") ->
                  let resources' =
                    match Pdf.lookup_direct pdf "/Resources" xobj with
                    | Some r -> r
                    | None -> resources
                  in
                    Some (i, Pdf.parse_matrix pdf "/Matrix" xobj, resources')
              | _ -> None
  in
  let form_ops i resources = Pdfops.parse_operators pdf resources [Pdf.lookup_obj pdf i] in
  (* A stack of graphics states, which never pops its last entry, so as to
     survive unbalanced q/Q. *)
  let push stack = match !stack with h::_ -> stack := h::!stack | [] -> () in
  let pop stack = match !stack with _::(_::_ as t) -> stack := t | _ -> () in
  let set_top stack x = match !stack with _::t -> stack := x::t | [] -> () in
  let top stack = hd !stack in
  (* 1. Find the scales each form is drawn at, and the resources to use for it. *)
  let scales = Hashtbl.create 16 in
  let form_resources = Hashtbl.create 16 in
  let seen = Hashtbl.create 16 in
  let rec collect resources chain ctm ops =
    let stack = ref [ctm] in
      iter
        (function
         | Pdfops.Op_cm m -> set_top stack (Pdftransform.matrix_compose (top stack) m)
         | Pdfops.Op_q -> push stack
         | Pdfops.Op_Q -> pop stack
         | Pdfops.Op_Do name ->
             begin match form_of_name resources name with
             | Some (i, matrix, resources') when not (mem i chain) ->
                 let m = Pdftransform.matrix_compose (top stack) matrix in
                 let s = scale_of m in
                   if not (Hashtbl.mem seen (i, s)) then
                     begin
                       Hashtbl.add seen (i, s) ();
                       Hashtbl.replace scales i (s :: (try Hashtbl.find scales i with Not_found -> []));
                       if not (Hashtbl.mem form_resources i) then Hashtbl.add form_resources i resources';
                       collect resources' (i::chain) m (form_ops i resources')
                     end
             | _ -> ()
             end
         | _ -> ())
        ops
  in
  let page_ops = Hashtbl.create 16 in
    Cpdfpage.iter_pages
      (fun pagenum page ->
         let ops = Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content in
           Hashtbl.add page_ops pagenum ops;
           collect page.Pdfpage.resources [] Pdftransform.i_matrix ops)
      pdf
      range;
  (* 2. For each form, the worst-case factor, relative to the form's own space,
     at which a width inherited from where it is drawn is used for stroking,
     including via forms it draws in turn. None if no inherited width is used. *)
  let factors = Hashtbl.create 16 in
  let visiting = Hashtbl.create 16 in
  let rec inherit_factor i resources =
    match Hashtbl.find_opt factors i with
    | Some r -> r
    | None ->
        if Hashtbl.mem visiting i then None else
          begin
            Hashtbl.add visiting i ();
            let result = ref None in
            let add r = result := Some (match !result with None -> r | Some x -> worst x r) in
            (* Each entry is the CTM and whether the line width has been set. *)
            let stack = ref [(Pdftransform.i_matrix, false)] in
              iter
                (fun op ->
                   let ctm, set = top stack in
                     match op with
                     | Pdfops.Op_cm m -> set_top stack (Pdftransform.matrix_compose ctm m, set)
                     | Pdfops.Op_q -> push stack
                     | Pdfops.Op_Q -> pop stack
                     | Pdfops.Op_w _ -> set_top stack (ctm, true)
                     | Pdfops.Op_gs name when gs_line_width resources name <> None -> set_top stack (ctm, true)
                     | Pdfops.Op_S | Pdfops.Op_s | Pdfops.Op_B | Pdfops.Op_B' | Pdfops.Op_b | Pdfops.Op_b' when not set ->
                         add (scale_of ctm)
                     | Pdfops.Op_Do name when not set ->
                         begin match form_of_name resources name with
                         | Some (j, matrix, resources') ->
                             begin match inherit_factor j resources' with
                             | Some r -> add (scale_of (Pdftransform.matrix_compose ctm matrix) *. r)
                             | None -> ()
                             end
                         | None -> ()
                         end
                     | _ -> ())
                (form_ops i resources);
              Hashtbl.remove visiting i;
              Hashtbl.replace factors i !result;
              !result
          end
  in
  (* 3. Rewrite a content stream. [base] is the scale at which its own space is
     drawn. [lw] is the line width in effect at the start, if known. *)
  let rewrite ~base ~lw resources ops =
    let stack = ref [(Pdftransform.i_matrix, lw)] in
    let out = ref [] in
    let emit op = out := op :: !out in
      iter
        (fun op ->
           let ctm, lw = top stack in
             match op with
             | Pdfops.Op_w w ->
                 let w' = adjust (base *. scale_of ctm) w in
                   set_top stack (ctm, Some w');
                   emit (Pdfops.Op_w w')
             | Pdfops.Op_cm m ->
                 set_top stack (Pdftransform.matrix_compose ctm m, lw);
                 emit op
             | Pdfops.Op_q -> push stack; emit op
             | Pdfops.Op_Q -> pop stack; emit op
             | Pdfops.Op_gs name ->
                 emit op;
                 begin match gs_line_width resources name with
                 | Some w ->
                     let w' = adjust (base *. scale_of ctm) w in
                       set_top stack (ctm, Some w');
                       emit (Pdfops.Op_w w')
                 | None -> ()
                 end
             | Pdfops.Op_Do name ->
                 begin match form_of_name resources name, lw with
                 | Some (j, matrix, resources'), Some v ->
                     begin match inherit_factor j resources' with
                     | Some r ->
                         let s = base *. scale_of (Pdftransform.matrix_compose ctm matrix) *. r in
                           if s = 0. || Float.is_nan s || comparison (v *. s) width then emit op else
                             iter emit [Pdfops.Op_q; Pdfops.Op_w (width /. s); op; Pdfops.Op_Q]
                     | None -> emit op
                     end
                 | _ -> emit op
                 end
             | _ -> emit op)
        ops;
      rev !out
  in
    (* Rewrite each form once, for the worst-case scale it is drawn at. Its
       line width at the start is inherited, so unknown. *)
    Hashtbl.iter
      (fun i ss ->
         let resources = Hashtbl.find form_resources i in
         let ops = rewrite ~base:(fold_left worst (hd ss) (tl ss)) ~lw:None resources (form_ops i resources) in
           match Pdf.lookup_obj pdf i, Pdfops.stream_of_ops ops with
           | Pdf.Stream ({contents = (dict, _)} as r), Pdf.Stream {contents = (_, Pdf.Got bytes)} ->
               (* The new data is uncompressed, so remove any filter, and set the new length. *)
               let dict = fold_left Pdf.remove_dict_entry dict ["/Filter"; "/DecodeParms"] in
                 r := (Pdf.add_dict_entry dict "/Length" (Pdf.Integer (Pdfio.bytes_size bytes)), Pdf.Got bytes)
           | _ -> ())
      scales;
    (* Rewrite each page. Its line width starts at the default of 1, so add an
       initial w if that would not itself pass the test. *)
    let thinpage pagenum page =
      let ops = try Hashtbl.find page_ops pagenum with Not_found -> [] in
      let initial = if comparison 1. width then [] else [Pdfops.Op_w width] in
      let lw = if initial = [] then 1. else width in
      let ops = initial @ rewrite ~base:1. ~lw:(Some lw) page.Pdfpage.resources ops in
        {page with Pdfpage.content = [Pdfops.stream_of_ops ops]}
    in
      Cpdfpage.process_pages (Pdfpage.ppstub thinpage) pdf range

(* Parse the new content to make sure syntactically ok, append
 * as required. Rewrite the content *)
let append_page_content_page fast s before pdf n page =
  if s = "" then page else
    let ops =
      Pdfops.parse_stream pdf page.Pdfpage.resources [bytes_of_string s] 
    in
      (if before then Pdfpage.prepend_operators else Pdfpage.postpend_operators)
      pdf ops ~fast page

let append_page_content_page_ops fast ops before pdf n page =
  if ops = [] then page else
    (if before then Pdfpage.prepend_operators else Pdfpage.postpend_operators)
    pdf ops ~fast page

let append_page_content s before fast range pdf =
  Cpdfpage.process_pages (Pdfpage.ppstub (append_page_content_page fast s before pdf)) pdf range

let append_page_content_multiple ss before fast pdf =
  Cpdfpage.process_pages (Pdfpage.ppstub (fun n page -> append_page_content_page fast (List.nth ss (n - 1)) before pdf n page)) pdf (ilist 1 (Pdfpage.endpage pdf))

let append_page_content_multiple_ops opss before fast pdf =
  Cpdfpage.process_pages (Pdfpage.ppstub (fun n page -> append_page_content_page_ops fast (List.nth opss (n - 1)) before pdf n page)) pdf (ilist 1 (Pdfpage.endpage pdf))

let rec dict_entry_single_object f pdf = function
  | (Pdf.Dictionary d) -> f (Pdf.recurse_dict (dict_entry_single_object f pdf) d)
  | (Pdf.Stream {contents = (Pdf.Dictionary dict, data)}) ->
      f (Pdf.Stream {contents = (Pdf.recurse_dict (dict_entry_single_object f pdf) dict, data)})
  | Pdf.Array a -> Pdf.recurse_array (dict_entry_single_object f pdf) a
  | x -> x

let print_dict_entry ~utf8 pdf key =
  let f d =
    match Pdf.lookup_direct pdf key d with
    | Some v -> Printf.printf "%s\n" (Pdfwrite.string_of_pdf v); d
    | None -> d
  in
    Pdf.objselfmap (dict_entry_single_object f pdf) pdf;
    pdf.Pdf.trailerdict <- dict_entry_single_object f pdf pdf.Pdf.trailerdict

let get_dict_entries ~utf8 pdf key =
  let es = ref [] in
  let f d =
    match Pdf.lookup_direct pdf key d with
    | Some v -> es := Cpdfjson.json_of_object ~utf8 ~clean_strings:true pdf (fun _ -> ()) ~no_stream_data:false ~parse_content:false v::!es; d
    | None -> d
  in
    Pdf.objselfmap (dict_entry_single_object f pdf) pdf;
    pdf.Pdf.trailerdict <- dict_entry_single_object f pdf pdf.Pdf.trailerdict;
    let arr = `List (rev !es) in
      (Pdfio.bytes_of_string (Cpdfyojson.Safe.to_string arr))

let remove_clipping_ops pdf resources content =
  let ops = Pdfops.parse_operators pdf resources content in
    let rec process a = function
      Pdfops.Op_W::Pdfops.Op_n::t -> process (Pdfops.Op_n::a) t
    | h::t -> process (h::a) t
    | [] -> rev a
    in
      [Pdfops.stream_of_ops (process [] ops)] 

let remove_clipping pdf range =
  let remove_clipping_page _ page =
    let content' =
      remove_clipping_ops pdf page.Pdfpage.resources page.Pdfpage.content
    in
      Pdfpage.process_xobjects pdf page remove_clipping_ops;
      {page with Pdfpage.content = content'}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub remove_clipping_page) pdf range

(* Join each page's content streams into one, by parsing and rewriting the
content, which also drops comments and normalises malformed operators. Pages
with the same list of content streams share the result. *)
let join_content_streams pdf range =
  let joined = Hashtbl.create 16 in
  let join_page _ page =
    let key =
      option_map (function Pdf.Indirect i -> Some i | _ -> None) page.Pdfpage.content
    in
    let shareable = length key = length page.Pdfpage.content in
      match if shareable then Hashtbl.find_opt joined key else None with
      | Some stream -> {page with Pdfpage.content = [stream]}
      | None ->
          let ops = Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content in
          let stream = Pdf.Indirect (Pdf.addobj pdf (Pdfops.stream_of_ops ops)) in
            if shareable then Hashtbl.add joined key stream;
            {page with Pdfpage.content = [stream]}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub join_page) pdf range

(* Remove comments from page content, form XObjects (which include annotation
appearance streams), tiling patterns and Type 3 glyph descriptions. Content
streams shared between pages are processed once, and stay shared. *)
let remove_page_comments pdf =
  let warn what e =
    Pdfe.log (Printf.sprintf "Warning: could not remove comments from %s: %s\n" what (Printexc.to_string e))
  in
  (* Form XObjects, tiling patterns and Type 3 glyphs, with their resources *)
  let others = ref [] in
    Pdf.objiter
      (fun i o ->
         match o with
         | Pdf.Stream {contents = (Pdf.Dictionary _ as dict, _)} ->
             if Pdf.lookup_direct pdf "/Subtype" dict = Some (Pdf.Name "/Form")
             || Pdf.lookup_direct pdf "/PatternType" dict = Some (Pdf.Integer 1)
             then
               let resources = match Pdf.lookup_direct pdf "/Resources" dict with Some r -> r | None -> Pdf.Dictionary [] in
                 others := (i, resources) :: !others
         | Pdf.Dictionary _ when Pdf.lookup_direct pdf "/Subtype" o = Some (Pdf.Name "/Type3") ->
             let resources = match Pdf.lookup_direct pdf "/Resources" o with Some r -> r | None -> Pdf.Dictionary [] in
               begin match Pdf.lookup_direct pdf "/CharProcs" o with
               | Some (Pdf.Dictionary procs) ->
                   iter (function (_, Pdf.Indirect p) -> others := (p, resources) :: !others | _ -> ()) procs
               | _ -> ()
               end
         | _ -> ())
      pdf;
    iter
      (fun (i, resources) ->
         match Pdfops.remove_comments pdf resources [Pdf.Indirect i] with
         | [Pdf.Indirect _] -> ()
         | [s] -> Pdf.addobj_given_num pdf (i, s)
         | _ -> ()
         | exception e -> warn (Printf.sprintf "object %i" i) e)
      (setify !others);
    let processed = Hashtbl.create 64 in
    let remove_page n page =
      let key =
        option_map (function Pdf.Indirect i -> Some i | _ -> None) page.Pdfpage.content
      in
      let shareable = length key = length page.Pdfpage.content in
        match if shareable then Hashtbl.find_opt processed key else None with
        | Some content -> {page with Pdfpage.content}
        | None ->
            match Pdfops.remove_comments pdf page.Pdfpage.resources page.Pdfpage.content with
            | content ->
                let content =
                  map (function Pdf.Indirect _ as x -> x | s -> Pdf.Indirect (Pdf.addobj pdf s)) content
                in
                  if shareable then Hashtbl.add processed key content;
                  {page with Pdfpage.content}
            | exception e -> warn (Printf.sprintf "page %i" n) e; page
    in
      Cpdfpage.process_pages (Pdfpage.ppstub remove_page) pdf (ilist 1 (Pdfpage.endpage pdf))

(* Empty string is trailerdict. Begins with / and it's a chain separated by
   commas. Begins with P and it's a page number then a (possibly empty) chain.
   Otherwise it's an object number (0 = trailerdict) then a (possibly empty)
   chain. *)
let split_chain str =
  map (fun x -> "/" ^ x) (tl (String.split_on_char '/' str))

let find_obj pdf objspec =
  let simple_obj obj =
    if obj = 0 then pdf.Pdf.trailerdict else Pdf.lookup_obj pdf obj
  in
  let chain_obj objnum chain =
    let obj = if objnum = 0 then pdf.Pdf.trailerdict else Pdf.lookup_obj pdf objnum in
    match Pdf.lookup_chain pdf obj chain with
    | Some x -> x
    | None -> raise (Pdf.PDFError ("find_obj: Chain not found " ^ objspec))
  in
    match explode objspec with
    | 'P'::more ->
        let number, chain =
          let digits, rest = cleavewhile isdigit more in
            List.nth (Pdf.page_reference_numbers pdf) (int_of_string (implode digits) - 1),
            begin match split_chain (implode rest) with [""] -> [] | x -> x end
        in
          chain_obj number chain
    | '/'::more -> chain_obj 0 (split_chain (implode ('/'::more)))
    | [] -> simple_obj 0
    | l ->
        let digits, rest = cleavewhile isdigit l in
          chain_obj (int_of_string (implode digits)) (split_chain (implode rest))

let replace_obj pdf objspec obj =
  try Pdf.replace_chain pdf (split_chain objspec) obj with
    _ -> raise (Pdf.PDFError ("replace_obj: Chain not found " ^ objspec))

let remove_obj pdf objspec =
  Pdf.removeobj pdf (int_of_string objspec)

(* Replace a stream from a file e.g 4=data.dat replaces contents of object 4.
   The stream dictionary is altered only to correct the length. *)
let replace_stream pdf objspec filename =
  let data = Pdfio.bytes_of_string (contents_of_file filename) in
    begin match find_obj pdf objspec with
    | Pdf.Stream ({contents = dict, stream} as s) ->
        s := (Pdf.add_dict_entry dict "/Length" (Pdf.Integer (bytes_size data)), Pdf.Got data)
    | _ -> error "not a stream"
    end

let remove_marked_content_ops pdf resources content =
  let ops = Pdfops.parse_operators pdf resources content in
    let rec process a = function
      (Pdfops.Op_MP _ | Pdfops.Op_DP _ | Pdfops.Op_BMC _ | Pdfops.Op_BDC _ | Pdfops.Op_EMC)::t -> process a t
    | h::t -> process (h::a) t
    | [] -> rev a
    in
      [Pdfops.stream_of_ops (process [] ops)] 

let remove_marked_content pdf range =
  let remove_marked_content_page _ page =
    let content' =
      remove_marked_content_ops pdf page.Pdfpage.resources page.Pdfpage.content
    in
      Pdfpage.process_xobjects pdf page remove_marked_content_ops;
      {page with Pdfpage.content = content'}
  in
    Cpdfpage.process_pages (Pdfpage.ppstub remove_marked_content_page) pdf range
