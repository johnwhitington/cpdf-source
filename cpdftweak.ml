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

(* Set a minimum line width to avoid dropout *)
let thinlines range width pdf =
 let comparison, width = if width < 0. then ( <= ), ~-.width else ( >= ), width in
 let thinpage _ page =
    let operators =
      Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content
    in
      let ctmstack = ref [ref Pdftransform.i_matrix] in
        let scaleof_ctm () =
          try
            match Pdftransform.decompose (!(hd !ctmstack)) with
              (scale, _, _, _, _, _) ->
                 scale
          with
            Failure _ (*"hd"*) -> 1.
        in
          let rec replace_operators prev = function
            | [] -> rev prev
            | (Pdfops.Op_w w)::more ->
              (* Alter width. *)
              let width' = width /. scaleof_ctm () in
                let w' =
                  if comparison w width' then Pdfops.Op_w w else Pdfops.Op_w width'
                in
                  replace_operators (w'::prev) more
            | (Pdfops.Op_cm m)::more ->
                (* Update CTM *)
                begin try 
                  let top = hd !ctmstack in
                    top := Pdftransform.matrix_compose !top m
                with
                  Failure _ (*"hd"*) -> error "Malformed file."
                end;
                replace_operators ((Pdfops.Op_cm m)::prev) more
            | Pdfops.Op_q::more ->
                (* Push stack *)
                begin try
                  ctmstack =| ref (!(hd !ctmstack))
                with
                  Failure _ (*"hd"*) -> error "Malformed file"
                end;
                replace_operators (Pdfops.Op_q::prev) more
            | Pdfops.Op_Q::more ->
                (* Pop stack *)
                begin try
                  ctmstack := tl !ctmstack
                with
                  Failure _ (*"tl"*) -> error "Malformed file"
                end;
                replace_operators (Pdfops.Op_Q::prev) more
            | (Pdfops.Op_gs gsname)::more ->
                (* Perhaps insert [Op_w]. *)
                let opw =
                  match Pdf.lookup_direct pdf "/ExtGState" page.Pdfpage.resources with
                  | None -> []
                  | Some ext_state_dict ->
                      match Pdf.lookup_direct pdf gsname ext_state_dict with
                      | None -> []
                      | Some gdict ->
                          match Pdf.lookup_direct pdf "/LW" gdict with
                          | Some s -> (try [Pdfops.Op_w (Pdf.getnum pdf s)] with _ -> [])
                          | None -> []
                in
                  replace_operators (opw @ ((Pdfops.Op_gs gsname)::prev)) more
            | x::more -> replace_operators (x::prev) more
          in
            let operators = replace_operators [] operators in
              (* 2. Add an initial 'w' if width more than default width *)
              let operators =
                if width > 1. || width < 1. then (Pdfops.Op_w width)::operators else operators
              in
                let content' = [Pdfops.stream_of_ops operators] in
                  {page with Pdfpage.content = content'} 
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
