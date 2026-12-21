open Pdfutil
open Cpdferror

(* Implements the Matterhorn checks for PDF/UA-1 except for:

   Unimplemented:
     31-011--016,018,030 Require looking inside font files. These raise
     MatterhornUnimplemented, and so are omitted from the results.

   Partially implemented:
     31-027, 10-001 Fonts whose glyph names can only be known by looking
     inside the font file are skipped. *)

type subformat =
  | PDFUA1
  | PDFUA2

let subformat_of_string = function
  | "PDF/UA-1" -> PDFUA1
  | "PDF/UA-2" -> PDFUA2
  | _ -> error "Unknown subformat"

exception MatterhornError of Cpdfyojson.Safe.t

exception MatterhornUnimplemented

let merror () = raise (MatterhornError `Null)
let merror_str s = raise (MatterhornError (`String s))
let unimpl () = raise MatterhornUnimplemented

(* A simple type for structure trees, for doing structure checks. For now just
   the element name, and its children. *)
type st = E of string * st list

(* Now one which contains the attributes too. *)
type st2 = E2 of string * string list * st2 list

let print_children (E (n, cs)) =
  Printf.printf "%S: " n;
  iter (fun (E (n, _)) -> Printf.printf "%S " n) cs;
  flprint "\n"

(* Read attributes. *)
let rec read_single pdf d =
  match Pdf.direct pdf d with
  | Pdf.Dictionary d -> map fst d
  | Pdf.Stream s -> read_single pdf (fst !s)
  | Pdf.Name n -> [n]
  | x -> error ("read_single: " ^ Pdfwrite.string_of_pdf x)

let read_a pdf n stnode =
  match Pdf.lookup_direct pdf n stnode with
  | Some (Pdf.Array attrs) ->
      let attrs = keep (function Pdf.Integer _ -> false | _ -> true) attrs in
        flatten (map (read_single pdf) attrs)
  | Some (Pdf.Name n) -> [n]
  | Some (Pdf.Dictionary d) ->
      read_single pdf (Pdf.Dictionary d)
  | Some (Pdf.Stream s) ->
      read_single pdf (Pdf.Stream s)
  | Some _ -> []
  | None -> []

(* Read the class names in /C, and look each up in the ClassMap, returning the
   attribute names its attribute object or objects define. *)
let read_c pdf classmap stnode =
  let names =
    match Pdf.lookup_direct pdf "/C" stnode with
    | Some (Pdf.Array cs) -> option_map (function Pdf.Name n -> Some n | _ -> None) (map (Pdf.direct pdf) cs)
    | Some (Pdf.Name n) -> [n]
    | _ -> []
  in
    flatten
      (map
        (fun n ->
           match Pdf.lookup_direct pdf n classmap with
           | Some (Pdf.Array attrs) ->
               flatten (map (read_single pdf) (keep (function Pdf.Integer _ -> false | _ -> true) attrs))
           | Some x -> read_single pdf x
           | None -> [])
        names)

let read_attributes pdf classmap stnode =
  let from_a = read_a pdf "/A" stnode in
  let from_c = read_c pdf classmap stnode in
  (* Prefer entries from a, but we are just testing for presence, so merely setify *)
  let attrs = setify (from_a @ from_c) in
  (* For now, stick /ID, /Alt, /ActualText in here too. *)
  let alt =
    match Pdf.lookup_direct pdf "/Alt" stnode with | Some _ -> ["/Alt"] | None -> []
  in
  let id =
    match Pdf.lookup_direct pdf "/ID" stnode with | Some _ -> ["/ID"] | None -> []
  in
  let at =
    match Pdf.lookup_direct pdf "/ActualText" stnode with | Some _ -> ["/ActualText"] | None -> []
  in
  let pageref =
    match Pdf.direct pdf stnode with
    | Pdf.Dictionary d ->
        begin match lookup "/Pg" d with
        | Some (Pdf.Indirect i) ->
            ["_" ^ string_of_int i]
        | _ -> []
        end
    | _ -> []
  in
    attrs @ id @ at @ alt @ pageref

(* Read the structure tree. Marked content references (MCIDs and MCR
   dictionaries) and object references (OBJR dictionaries) in /K are dropped,
   so that each node's children are just its child structure elements. An
   object which appears twice (a cycle, or an element with two parents) is an
   error. *)
let read_st_inner pdf classmap root =
  let visited = Hashtbl.create 1024 in
  let is_content_reference x =
    match Pdf.direct pdf x with
    | Pdf.Integer _ -> true
    | Pdf.Dictionary d ->
        begin match lookup "/Type" d with
        | Some (Pdf.Name ("/MCR" | "/OBJR")) -> true
        | _ -> lookup "/S" d = None && (lookup "/MCID" d <> None || lookup "/Obj" d <> None)
        end
    | _ -> false
  in
  let rec read stnode =
    begin match stnode with
    | Pdf.Indirect i ->
        if Hashtbl.mem visited i
          then error (Printf.sprintf "object %i appears more than once in the structure tree" i)
          else Hashtbl.add visited i ()
    | _ -> ()
    end;
    let s =
      match Pdf.lookup_direct pdf "/S" stnode with
      | Some (Pdf.Name s) -> s
      | _ -> ""
    in
    let attrs = read_attributes pdf classmap stnode in
    let kids =
      match Pdf.lookup_immediate "/K" (Pdf.direct pdf stnode) with
      | None -> []
      | Some k ->
          match Pdf.direct pdf k with
          | Pdf.Array a -> a
          | Pdf.Dictionary _ -> [k]
          | Pdf.Integer _ | Pdf.Null -> []
          | _ -> error "malformed st node"
    in
      E2 (s, attrs, map read (lose is_content_reference kids))
  in
    read root

let read_st_basic pdf =
  match Pdf.lookup_obj pdf pdf.Pdf.root with
  | Pdf.Dictionary d ->
      begin match lookup "/StructTreeRoot" d with
      | None -> E2 ("/StructTreeRoot", [], [])
      | Some st ->
          let classmap =
            match Pdf.lookup_direct pdf "/ClassMap" st with Some c -> c | None -> Pdf.Dictionary []
          in
            match read_st_inner pdf classmap st with
            | E2 (_, a, b) -> E2 ("/StructTreeRoot", a, b)
      end
  | _ -> error "read_st no root"

(* Rewrite a tree according to a rolemap. *)
let rec rewrite_st rolemap (E2 (n, attr, cs)) =
  let rec rewrite_st_name rolemap n =
    match List.assoc_opt n rolemap with
    | Some n' -> rewrite_st_name rolemap n'
    | None -> n
  in
    E2 (rewrite_st_name rolemap n, attr, map (rewrite_st rolemap) cs)

let read_rolemap pdf = function
  | Pdf.Dictionary d ->
      option_map (function (k, Pdf.Name v) -> Some (k, v) | _ -> None) d
  | _ -> Pdfe.log "read_rolemap: /RoleMap is not a dictionary, ignoring\n"; []

let read_st2 pdf =
  let rolemap =
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/RoleMap"] with
    | Some rm -> read_rolemap pdf rm
    | None -> []
  in
    rewrite_st rolemap (read_st_basic pdf)

let rec st_of_st2 = function E2 (a, _, cs) -> E (a, map st_of_st2 cs)

let rolemap_of pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/RoleMap"] with
  | Some rm -> read_rolemap pdf rm
  | None -> []

(* The structure type of a structure element, after role mapping. The rolemap
   has been checked for circularity before any test runs. *)
let struct_type pdf rolemap elem =
  let rec follow n = match List.assoc_opt n rolemap with Some n' -> follow n' | None -> n in
    match Pdf.lookup_direct pdf "/S" elem with
    | Some (Pdf.Name n) -> follow n
    | _ -> ""

(* Every structure element in the structure tree, direct or indirect, each
   once, as direct objects. *)
let struct_elems pdf =
  let visited = Hashtbl.create 1024 in
  let out = ref [] in
  let rec walk node =
    let seen = match node with Pdf.Indirect i -> Hashtbl.mem visited i | _ -> false in
      if not seen then begin
        begin match node with Pdf.Indirect i -> Hashtbl.add visited i () | _ -> () end;
        let d = Pdf.direct pdf node in
          begin match d with
          | Pdf.Dictionary dd when lookup "/S" dd <> None -> out := d :: !out
          | _ -> ()
          end;
          match Pdf.lookup_immediate "/K" d with
          | Some k ->
              begin match Pdf.direct pdf k with
              | Pdf.Array a -> iter walk a
              | Pdf.Dictionary _ -> walk k
              | _ -> ()
              end
          | None -> ()
      end
  in
    begin match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"] with
    | Some _ ->
        begin match Pdf.lookup_obj pdf pdf.Pdf.root with
        | Pdf.Dictionary d -> (match lookup "/StructTreeRoot" d with Some r -> walk r | None -> ())
        | _ -> ()
        end
    | None -> ()
    end;
    rev !out

let rec st_mem p = function
  | E (s, _) when p s -> true
  | E (_, cs) -> List.exists (st_mem p) cs

let string_of_st st =
  let rec convert (E (s, ks)) = `Tuple [`String s; `List (map convert ks)] in
    Cpdfyojson.Safe.pretty_to_string (convert st)

(* Replace named property lists in BDC operators (e.g /P /MC0 BDC) with the
   dictionary they name in the /Properties resource, so that, for example,
   their /MCID entries can be seen. *)
let resolve_properties pdf resources ops =
  map
    (function
     | Pdfops.Op_BDC (tag, Pdf.Name n) as op ->
         begin match Pdf.lookup_chain pdf resources ["/Properties"; n] with
         | Some props -> Pdfops.Op_BDC (tag, props)
         | None -> op
         end
     | op -> op)
    ops

let parse_with_properties pdf resources content =
  resolve_properties pdf resources (Pdfops.parse_operators pdf resources content)

let form_xobject_numbers pdf =
  Pdf.objselect
    (function Pdf.Stream s when Pdf.lookup_direct pdf "/Subtype" (Pdf.Stream s) = Some (Pdf.Name "/Form") -> true | _ -> false)
    pdf

let form_xobject_resources pdf stream =
  match Pdf.lookup_direct pdf "/Resources" stream with Some d -> d | None -> Pdf.Dictionary []

(* Return a list of ops for all pages and form xobjects in a document. *)
let all_ops ?(xobjects=true) pdf =
  let form_xobject_ops =
    if xobjects then
      map
       (fun streamnum ->
          let stream = Pdf.lookup_obj pdf streamnum in
            parse_with_properties pdf (form_xobject_resources pdf stream) [stream])
       (form_xobject_numbers pdf)
     else
       []
  in
  let page_ops =
    map
      (fun page -> parse_with_properties pdf page.Pdfpage.resources page.Pdfpage.content)
      (Pdfpage.pages_of_pagetree pdf)
  in
    form_xobject_ops @ page_ops

(* Classify a marked content operator as beginning an artifact, beginning real
   (tagged) content, or beginning some other marked content, such as optional
   content (/OC) or a form field (/Tx). *)
type mc = Artifact | Content | Other

let classify_mc pdf = function
  | Pdfops.Op_BMC "/Artifact" | Pdfops.Op_BDC ("/Artifact", _) -> Artifact
  | Pdfops.Op_BDC (_, props) when Pdf.lookup_direct pdf "/MCID" props <> None -> Content
  | _ -> Other

(* Walk the ops, keeping a stack of open marked content sections. When
   [inner] is entered while [outer] is open, it is an error. *)
let check_mc_nesting pdf ~inner ~outer ops =
  let rec walk stack = function
    | [] -> ()
    | (Pdfops.Op_BMC _ | Pdfops.Op_BDC _ as op)::t ->
        let c = classify_mc pdf op in
          if c = inner && mem outer stack then merror ();
          walk (c::stack) t
    | Pdfops.Op_EMC::t -> walk (match stack with [] -> [] | _::r -> r) t
    | _::t -> walk stack t
  in
    walk [] ops

(* Content marked as Artifact is present inside tagged content. *)
let matterhorn_01_003 _ _ pdf =
  iter (check_mc_nesting pdf ~inner:Artifact ~outer:Content) (all_ops pdf)

(* Tagged content is present inside content marked as Artifact. *)
let matterhorn_01_004 _ _ pdf =
  iter (check_mc_nesting pdf ~inner:Content ~outer:Artifact) (all_ops pdf)

(* Content is neither marked as Artifact nor tagged as real content. *)

(* Which operations are real? *)
let op_is_real = function
  | Pdfops.(  Op_m _ | Op_l _ | Op_c _ | Op_v _ | Op_y _ | Op_h | Op_re _ | Op_S | Op_s | Op_f | Op_F | Op_f'
            | Op_B | Op_B' | Op_b | Op_b' | Op_W | Op_W' | Op_Tj _ | Op_TJ _ | Op_' _ 
            | Op_'' _ | Op_sh _ | InlineImage _ | Op_Do _) -> true
  | _ -> false

(* Look at a list of ops and return operators neither marked as neither
   artifect nor content. Assumes artifact/content markers not nested - so each
   op is either unmarked, marked as artifact or marked as content. But, of
   course, other marked content may be present. If it is, it must be properly
   nested. *)
let rec naked_ops acc stack = function
  | [] -> rev acc
  | Pdfops.Op_BDC (_, Pdf.Dictionary d)::t when lookup "/MCID" d <> None -> naked_ops acc (Content::stack) t
  | Pdfops.Op_BDC ("/Artifact", _)::t -> naked_ops acc (Artifact::stack) t
  | Pdfops.Op_BDC _::t -> naked_ops acc (Other::stack) t
  | Pdfops.Op_BMC ("/Span" | "/Artifact")::t -> naked_ops acc (Artifact::stack) t
  | Pdfops.Op_BMC _::t -> naked_ops acc (Other::stack) t
  | Pdfops.Op_EMC::t ->
      if stack = [] then merror_str "empty stack" else naked_ops acc (tl stack) t
  | h::t ->
      if List.exists (function Artifact | Content -> true | _ -> false) stack || not (op_is_real h)
        then naked_ops acc stack t
        else naked_ops (h::acc) stack t

let print_ops =
  iter (fun op -> Printf.printf "%s\n" (Pdfops.string_of_op op))

(* We may still have sequences of path-creation operators followed by W or W*. Strip any such. *)
let is_path_construction_operator = function
  | Pdfops.Op_m _ | Pdfops.Op_l _ | Pdfops.Op_c _ | Pdfops.Op_v _ | Pdfops.Op_y _ | Pdfops.Op_h | Pdfops.Op_re _ -> true
  | _ -> false

let rec filter_clipping_operations a = function
  | (Pdfops.Op_W | Pdfops.Op_W')::t ->
      let _, r = cleavewhile is_path_construction_operator t in
        filter_clipping_operations a r
  | h::t -> filter_clipping_operations (h::a) t
  | [] -> a

let matterhorn_01_005 _ _ pdf =
  iter
    (fun ops ->
       if List.exists op_is_real (let n = filter_clipping_operations [] (rev (naked_ops [] [] ops)) in (*print_ops n;*) n) then merror ())
    (all_ops ~xobjects:false pdf)

(* Suspects entry has a value of true. *)
let matterhorn_01_007 _ _ pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/MarkInfo"; "/Suspects"] with
  | Some (Pdf.Boolean true) -> merror ()
  | _ -> ()

let standard_structure_types_2008 =
  ["/Document"; "/Part"; "/Sect"; "/Div"; "/NonStruct"; "/P"; "/H1"; "/H2";
  "/H3"; "/H4"; "/H5"; "/H6"; "/H"; "/Lbl"; "/Span"; "/Link"; "/Annot";
  "/Form"; "/Ruby"; "/RB"; "/RT"; "/RP"; "/Warichu"; "/WT"; "/WP"; "/L"; "/LI";
  "/LBody"; "/Table"; "/TR"; "/TH"; "/TD"; "/THead"; "/TBody"; "/TFoot";
  "/Caption"; "/Figure"; "/Formula"; "/Art"; "/BlockQuote"; "/TOC"; "/TOCI";
  "/Index"; "/Private"; "/Quote"; "/Note"; "/Reference"; "/Code"; "/BibEntry"]

let rec follow_standard rm n =
  match List.assoc_opt n rm with
  | None -> raise Exit
  | Some x when mem x standard_structure_types_2008 -> ()
  | Some x -> follow_standard rm x

let circular rm =
  let rec circular n k rm =
    n < 0 || match List.assoc_opt k rm with None -> false | Some k' -> circular (n - 1) k' rm
  in
    List.exists (fun k -> circular (length rm) k rm) (map fst rm)

(* One or more non-standard tag’s mapping does not terminate with a standard
type. *)
(* We check both the RoleMap's own entries, and the structure types used in the
   tree (after role mapping), since a non-standard type with no RoleMap entry
   at all also fails to map to a standard type. *)
let matterhorn_02_001 st _ pdf =
  let rolemap =
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/RoleMap"] with
    | Some rm -> read_rolemap pdf rm
    | None -> []
  in
  if circular rolemap then () else (* Reported by 02-003 *)
    let from_rolemap =
      option_map (fun x -> try follow_standard rolemap x; None with Exit -> Some x) (map fst rolemap)
    in
    let rec unmapped (E (n, cs)) =
      (if n = "" || n = "/StructTreeRoot" || mem n standard_structure_types_2008 then [] else [n])
      @ flatten (map unmapped cs)
    in
    let bad = setify (from_rolemap @ unmapped st) in
      if bad <> [] then merror_str (String.concat " " bad)

(* A circular mapping exists. *)
let matterhorn_02_003 _ _ pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/RoleMap"] with
  | Some rm ->
      let rolemap = read_rolemap pdf rm in
        if circular rolemap then
          merror_str "STOP. If rolemap circular, cannot proceed with other checks."
          (* We never reach here in normal use. This is pre-checked. *)
  | None -> ()

(* One or more standard types are remapped. *)
let matterhorn_02_004 _ _ pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/RoleMap"] with
  | Some rm ->
      let rolemap = read_rolemap pdf rm in
        iter (function k -> if mem k standard_structure_types_2008 then merror_str k) (map fst rolemap)
  | None -> ()

(* Document does not contain an XMP metadata stream *)
let matterhorn_06_001 _ _ pdf =
  match Cpdfmetadata.get_metadata pdf with
  | Some _ -> ()
  | None -> merror ()

(* The XMP metadata stream in the Catalog dictionary does not include the
   PDF/UA identifier. *)
let matterhorn_06_002 _ _ pdf =
  match Cpdfmetadata.get_metadata pdf with
  | Some metadata ->
      let _, tree = Cpdfmetadata.xmltree_of_bytes metadata in
        begin match Cpdfmetadata.get_data_for Cpdfmetadata.pdfuaid "part" tree with
        | Some part when String.trim part = "1" -> ()
        | Some part -> merror_str ("pdfuaid:part is " ^ part ^ ", not 1")
        | None -> merror ()
        end
  | None -> () (* case covered by test 06_001 above, no need for two failures *)

(* XMP metadata stream does not contain dc:title *)
let matterhorn_06_003 _ _ pdf =
  match Cpdfmetadata.get_metadata pdf with
  | Some metadata ->
      let _, tree = Cpdfmetadata.xmltree_of_bytes metadata in
        begin match Cpdfmetadata.get_data_for Cpdfmetadata.dc "title" tree with
        | Some _ -> ()
        | None -> merror ()
        end
  | None -> () (* case covered by test 06_001 above, no need for two failures *)

(* ViewerPreferences dictionary of the Catalog dictionary does not contain a
   DisplayDocTitle entry. *)
let matterhorn_07_001 _ _ pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/ViewerPreferences"; "/DisplayDocTitle"] with
  | None -> merror ()
  | _ -> ()

(* ViewerPreferences dictionary of the Catalog dictionary contains a
   DisplayDocTitle entry with a value of false. *)
let matterhorn_07_002 _ _ pdf = 
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/ViewerPreferences"; "/DisplayDocTitle"] with
  | Some (Pdf.Boolean false) -> merror ()
  | _ -> ()

(* A table-related structure element is used in a way that does not conform to
   the syntax defined in ISO 32000-1, Table 337. A Table contains an optional
   Caption (first or last), then either one or more TRs, or an optional THead,
   one or more TBody and an optional TFoot. THead, TBody and TFoot contain one
   or more TRs, and a TR one or more THs or TDs. Each must have the
   appropriate parent. Tables may be nested inside cells. *)
let matterhorn_09_004 st st2 pdf =
  let all_named ns = List.for_all (fun (E (n, _)) -> mem n ns) in
  let check_table_children cs =
    let cs =
      match cs, rev cs with
      | E ("/Caption", _)::cs, _ -> cs
      | _, E ("/Caption", _)::rcs -> rev rcs
      | _ -> cs
    in
      if cs = [] then merror_str "/Table has no rows" else
      if all_named ["/TR"] cs then () else
        let cs = match cs with E ("/THead", _)::cs -> cs | cs -> cs in
        let cs = match rev cs with E ("/TFoot", _)::rcs -> rev rcs | _ -> cs in
          if cs = [] || not (all_named ["/TBody"] cs) then
            merror_str "/Table children must be /TR, or /THead, /TBody, /TFoot"
  in
  let rec walk parent (E (n, cs)) =
    begin match n with
    | "/TR" when not (mem parent ["/Table"; "/THead"; "/TBody"; "/TFoot"]) ->
        merror_str ("/TR inside " ^ parent)
    | "/TH" | "/TD" when parent <> "/TR" ->
        merror_str (n ^ " inside " ^ parent)
    | "/THead" | "/TBody" | "/TFoot" when parent <> "/Table" ->
        merror_str (n ^ " inside " ^ parent)
    | _ -> ()
    end;
    begin match n with
    | "/Table" -> check_table_children cs
    | "/THead" | "/TBody" | "/TFoot" ->
        if cs = [] || not (all_named ["/TR"] cs) then merror_str (n ^ " must contain one or more /TR")
    | "/TR" ->
        if cs = [] || not (all_named ["/TH"; "/TD"] cs) then merror_str "/TR must contain one or more /TH or /TD"
    | _ -> ()
    end;
    iter (walk n) cs
  in
    walk "" st

(* A list-related structure element is used in a way that does not conform to
   Table 336 in ISO 32000-1. An L contains an optional Caption, then one or
   more LIs. We also allow a nested L directly inside an L, as ISO 32000-2
   does, since this is common. An LI contains one or more Lbl or LBody. An LI
   must be inside an L, and an LBody inside an LI. *)
let matterhorn_09_005 st st2 pdf =
  let rec walk parent (E (n, cs)) =
    begin match n with
    | "/LI" when parent <> "/L" -> merror_str ("/LI inside " ^ parent)
    | "/LBody" when parent <> "/LI" -> merror_str ("/LBody inside " ^ parent)
    | _ -> ()
    end;
    begin match n with
    | "/L" ->
        let items = match cs with E ("/Caption", _)::cs -> cs | cs -> cs in
          if items = [] then merror_str "No /LI in /L";
          iter (function E (("/LI" | "/L"), _) -> () | E (n, _) -> merror_str ("Child of /L must be /LI: " ^ n)) items
    | "/LI" ->
        if cs = [] then merror_str "Empty /LI";
        iter (function E (("/Lbl" | "/LBody"), _) -> () | E (n, _) -> merror_str ("Child of /LI must be /Lbl or /LBody: " ^ n)) cs
    | _ -> ()
    end;
    iter (walk n) cs
  in
    walk "" st

(* A TOC-related structure element is used in a way that does not conform to
   Table 333 in ISO 32000-1. A TOC contains TOCs and TOCIs; a TOCI contains
   TOC, Lbl, Reference, P or NonStruct; and a TOCI must be inside a TOC. *)
let matterhorn_09_006 st st2 pdf =
  let rec walk parent (E (n, cs)) =
    begin match n with
    | "/TOCI" when parent <> "/TOC" -> merror_str ("/TOCI inside " ^ parent)
    | "/TOC" ->
        iter (function E (("/TOC" | "/TOCI"), _) -> () | E (n, _) -> merror_str ("/TOC children must be /TOC or /TOCI: " ^ n)) cs
    | "/TOCI" ->
        iter
          (function
           | E (("/TOC" | "/Lbl" | "/Reference" | "/P" | "/NonStruct"), _) -> ()
           | E (n, _) -> merror_str ("Bad child of /TOCI: " ^ n))
          cs
    | _ -> ()
    end;
    iter (walk n) cs
  in
    walk "" st

(* A Ruby-related structure element is used in a way that does not conform to
   Table 338 in ISO 32000-1. *)
let matterhorn_09_007 st st2 pdf =
  let rec check_ruby = function
    | E ("/Ruby", cs) ->
        if List.exists (function (E (("/RB" | "/RT" | "/RP"), _)) -> false | _ -> true) cs then merror () 
    | E (_, cs) ->
        iter check_ruby cs
  in
    check_ruby st

(* A Warichu-related structure element is used in a way that does not conform
   to Table 338 in ISO 32000-1. *)
let matterhorn_09_008 st st2 pdf =
  let rec check_warichu = function
    | E ("/Warichu", cs) ->
        if List.exists (function (E (("/WT" | "/WP"), _)) -> false | _ -> true) cs then merror () 
    | E (_, cs) ->
        iter check_warichu cs
  in
    check_warichu st

(* The predefined CMaps of ISO 32000-1:2008, 9.7.5.2, Table 118. *)
let cmap_names =
  ["/GB-EUC-H";
   "/GB-EUC-V";
   "/GBpc-EUC-H";
   "/GBpc-EUC-V";
   "/GBK-EUC-H";
   "/GBK-EUC-V";
   "/GBKp-EUC-H";
   "/GBKp-EUC-V";
   "/GBK2K-H";
   "/GBK2K-V";
   "/UniGB-UCS2-H";
   "/UniGB-UCS2-V";
   "/UniGB-UTF16-H";
   "/UniGB-UTF16-V";
   "/B5pc-H";
   "/B5pc-V";
   "/HKscs-B5-H";
   "/HKscs-B5-V";
   "/ETen-B5-H";
   "/ETen-B5-V";
   "/ETenms-B5-H";
   "/ETenms-B5-V";
   "/CNS-EUC-H";
   "/CNS-EUC-V";
   "/UniCNS-UCS2-H";
   "/UniCNS-UCS2-V";
   "/UniCNS-UTF16-H";
   "/UniCNS-UTF16-V";
   "/83pv-RKSJ-H";
   "/90ms-RKSJ-H";
   "/90ms-RKSJ-V";
   "/90msp-RKSJ-H";
   "/90msp-RKSJ-V";
   "/90pv-RKSJ-H";
   "/Add-RKSJ-H";
   "/Add-RKSJ-V";
   "/EUC-H";
   "/EUC-V";
   "/Ext-RKSJ-H";
   "/Ext-RKSJ-V";
   "/H";
   "/V";
   "/UniJIS-UCS2-H";
   "/UniJIS-UCS2-V";
   "/UniJIS-UCS2-HW-H";
   "/UniJIS-UCS2-HW-V";
   "/UniJIS-UTF16-H";
   "/UniJIS-UTF16-V";
   "/KSC-EUC-H";
   "/KSC-EUC-V";
   "/KSCms-UHC-H";
   "/KSCms-UHC-V";
   "/KSCms-UHC-HW-H";
   "/KSCms-UHC-HW-V";
   "/KSCpc-EUC-H";
   "/UniKS-UCS2-H";
   "/UniKS-UCS2-V";
   "/UniKS-UTF16-H";
   "/UniKS-UTF16-V";
   "/Identity-H";
   "/Identity-V"]

(* Glyph names which map to Unicode: those in the Adobe Glyph List or the
   Symbol font, and, under the Adobe Glyph List Specification, names which
   after dropping any suffix from the first period consist of such names, or
   uniXXXX (one or more groups of four hex digits) or uXXXX[XX] names, joined
   by underscores (e.g /f_i). .notdef is not included. *)
let known_glyph_names = lazy (
  (* A copy, since glyph_hashes is shared and memoized. *)
  let h = Hashtbl.copy (Pdfglyphlist.glyph_hashes ()) in
    iter (fun (n, _) -> Hashtbl.replace h n []) Pdfglyphlist.name_to_symbol;
    h)

let agl_name n =
  Hashtbl.mem (Lazy.force known_glyph_names) n ||
  let is_hex c = (c >= '0' && c <= '9') || (c >= 'A' && c <= 'F') in
  let agl_component c =
    c <> "" &&
    (Hashtbl.mem (Lazy.force known_glyph_names) ("/" ^ c) ||
     (let l = String.length c in
        (l >= 7 && (l - 3) mod 4 = 0 && String.sub c 0 3 = "uni" && String.for_all is_hex (String.sub c 3 (l - 3))) ||
        (l >= 5 && l <= 7 && c.[0] = 'u' && String.for_all is_hex (String.sub c 1 (l - 1)))))
  in
  String.length n > 1 &&
  let n = String.sub n 1 (String.length n - 1) in
  let n = match String.index_opt n '.' with Some i -> String.sub n 0 i | None -> n in
    List.for_all agl_component (String.split_on_char '_' n)

(* Character code cannot be mapped to Unicode. *)
let matterhorn_10_001 _ _ pdf =
  (* Each font in the PDF must either, per 9.10.2 in the standard
      a) Have a /ToUnicode entry; or
      b) Be a simple font with a simple encoding; or
      c) Be a CIDFont matching certain parameters *)
  let check_diffs diffs =
    let names =
      match diffs with
      | Pdf.Array a -> option_map (function Pdf.Name n -> Some n | _ -> None) (map (Pdf.direct pdf) a)
      | _ -> []
    in
      match lose (fun n -> n = "/.notdef" || agl_name n) names with
      | [] -> ()
      | bad -> merror_str ("Unknown glyph names " ^ String.concat " " (setify bad))
  in
  (* c) A composite font which uses a predefined CMap other than Identity-H or
     Identity-V, or whose descendant CIDFont uses the Adobe-GB1, Adobe-CNS1,
     Adobe-Japan1 or Adobe-Korea1 character collection. *)
  let check_type0 font =
    let predefined_cmap =
      match Pdf.lookup_direct pdf "/Encoding" font with
      | Some (Pdf.Name ("/Identity-H" | "/Identity-V")) -> false
      | Some (Pdf.Name n) -> mem n cmap_names
      | _ -> false
    in
    let adobe_collection =
      match Pdf.lookup_chain pdf font ["/DescendantFonts"; "/[0]"; "/CIDSystemInfo"] with
      | Some info ->
          begin match Pdf.lookup_direct pdf "/Registry" info, Pdf.lookup_direct pdf "/Ordering" info with
          | Some (Pdf.String "Adobe"), Some (Pdf.String ("GB1" | "CNS1" | "Japan1" | "Korea1")) -> true
          | _ -> false
          end
      | None -> false
    in
      if not (predefined_cmap || adobe_collection) then
        merror_str "Type 0 font with no /ToUnicode, and neither a predefined CMap nor an Adobe character collection"
  in
  let check_font font =
    match Pdf.lookup_direct pdf "/ToUnicode" font with
    | Some _ -> (* a) *) ()
    | _ ->
        match Pdf.lookup_direct pdf "/Subtype" font with
        | Some (Pdf.Name "/Type0") -> check_type0 font
        | _ ->
          (* b) A simple font with a predefined encoding, or an encoding
             dictionary whose Differences, if any, use only known names. The
             BaseEncoding, if present, can only be one of the three predefined
             encodings. *)
          match Pdf.lookup_direct pdf "/Encoding" font with
          | Some (Pdf.Name ("/MacRomanEncoding" | "/MacExpertEncoding" | "/WinAnsiEncoding")) -> ()
          | Some (Pdf.Dictionary _ as d) ->
              begin match Pdf.lookup_direct pdf "/Differences" d with
              | Some diffs -> check_diffs diffs
              | None -> ()
              end
          | Some x -> merror_str ("Simple font with unknown /Encoding " ^ Pdfwrite.string_of_pdf x)
          | None ->
              match Pdf.lookup_direct pdf "/Subtype" font with
              | Some (Pdf.Name ("/Type1" | "/MMType1")) ->
                  () (* Uses the encoding built into the font program, which we do not read. *)
              | _ -> merror_str "Simple font with no /Encoding and no /ToUnicode"
  in
    let fonts = map (fun (_, _, _, _, _, x) -> x) (Cpdffont.list_fonts pdf (ilist 1 (Pdfpage.endpage pdf))) in
      iter
        (fun o ->
             match Pdf.lookup_direct pdf "/Type" o, Pdf.lookup_direct pdf "/Subtype" o with
             | Some (Pdf.Name "/Font"), Some (Pdf.Name ("/CIDFontType0" | "/CIDFontType2")) -> ()
             | Some (Pdf.Name "/Font"), _ -> check_font o
             | _ -> ())
        fonts

(* 11-001 to 11-006 are defined below, after the annotation helpers they use. *)

(* <Figure> tag alternative or replacement text missing. *)
let matterhorn_13_004 _ st2 pdf =
  let rec check_fig = function
  | E2 ("/Figure", attrs, cs) ->
      if not (mem "/Alt" attrs || mem "/ActualText" attrs) then merror ();
      iter check_fig cs
  | E2 (_, _, cs) ->
      iter check_fig cs
  in
    check_fig st2

let is_hnum s =
  match explode s with
  | ['/'; 'H'] -> false
  | '/'::'H'::(_::_ as cs) -> List.for_all isdigit cs
  | _ -> false

let num s = int_of_string (implode (tl (tl (explode s))))

let rec headings_list_of_tree (E (n, cs)) =
  (if is_hnum n then [n] else []) @ flatten (map headings_list_of_tree cs)

(* Does use numbered headings, but the first heading tag is not <H1>. *)
let matterhorn_14_002 st _ _ =
  match headings_list_of_tree st with
  | [] | "/H1"::_ -> ()
  | x::_ -> merror_str x

(* Numbered heading levels in descending sequence are skipped (Example: <H3>
   follows directly after <H1>). *)
(* We start from the first heading's level, so that a first heading other than
   <H1> is reported only by 14-002. *)
let matterhorn_14_003 st _ _ =
  let rec check l = function
  | [] -> ()
  | n::ns ->
      let nm = num n in
        if nm > l + 1 then merror_str (Printf.sprintf "%i -> %i" l nm) else check nm ns
  in
    match headings_list_of_tree st with
    | [] -> ()
    | h::t -> check (num h) t
  
(* A node contains more than one <H> tag. *)
let matterhorn_14_006 st st2 pdf =
  let found = ref false in
  let rec check_hs (E (_, cs)) =
    if length (option_map (function E ("/H", _) -> Some () | _ -> None) cs) > 1 then set found;
    iter check_hs cs
  in
    check_hs st;
    if !found then merror ()

(* Document uses both <H> and <H#> tags. *)
let matterhorn_14_007 st st2 pdf =
  if st_mem (eq "/H") st && st_mem is_hnum st then merror ()

(* In a table not organized with Headers attributes and IDs, a <TH> cell does
   not contain a Scope attribute.

   The standards do not define "organized with Headers attributes and IDs". We
   take the lenient reading: a table is so organized if any of its <TD> cells
   has a Headers attribute, and every ID named in a Headers attribute in the
   table is the ID of one of its <TH> cells. Otherwise, every <TH> must have a
   Scope. The cells of a table are those below it, but not those of tables
   nested inside it. We read the structure elements directly, since we need
   attribute values, not just their presence. *)

(* A structure tree with role-mapped types and the (direct) element
   dictionaries. Objects seen before are skipped, so cycles do not loop. *)
type raw_st = R of string * Pdf.pdfobject * raw_st list

let read_raw_st pdf =
  let rolemap = rolemap_of pdf in
  let visited = Hashtbl.create 1024 in
  let rec read node =
    match node with
    | Pdf.Indirect i when Hashtbl.mem visited i -> None
    | _ ->
        begin match node with Pdf.Indirect i -> Hashtbl.add visited i () | _ -> () end;
        match Pdf.direct pdf node with
        | Pdf.Dictionary d as elem when lookup "/S" d <> None ->
            let kids =
              match Pdf.lookup_immediate "/K" elem with
              | Some k ->
                  begin match Pdf.direct pdf k with
                  | Pdf.Array a -> a
                  | Pdf.Dictionary _ -> [k]
                  | _ -> []
                  end
              | None -> []
            in
              Some (R (struct_type pdf rolemap elem, elem, option_map read kids))
        | _ -> None
  in
    match Pdf.lookup_obj pdf pdf.Pdf.root with
    | Pdf.Dictionary d ->
        begin match lookup "/StructTreeRoot" d with
        | Some root ->
            let kids =
              match Pdf.lookup_direct pdf "/K" root with
              | Some (Pdf.Array a) -> a
              | Some _ -> (match Pdf.lookup_immediate "/K" (Pdf.direct pdf root) with Some k -> [k] | None -> [])
              | None -> []
            in
              R ("/StructTreeRoot", Pdf.direct pdf root, option_map read kids)
        | None -> R ("/StructTreeRoot", Pdf.Dictionary [], [])
        end
    | _ -> R ("/StructTreeRoot", Pdf.Dictionary [], [])

(* Look up an attribute in a structure element's attribute objects: those in
   /A, then those of its classes in /C via the ClassMap. *)
let lookup_attribute pdf classmap key elem =
  let objects_of = function
    | Some (Pdf.Array a) -> lose (function Pdf.Integer _ -> true | _ -> false) (map (Pdf.direct pdf) a)
    | Some x -> [x]
    | None -> []
  in
  let from_a = objects_of (Pdf.lookup_direct pdf "/A" elem) in
  let from_c =
    flatten
      (map
        (function Pdf.Name n -> objects_of (Pdf.lookup_direct pdf n classmap) | _ -> [])
        (objects_of (Pdf.lookup_direct pdf "/C" elem)))
  in
    match option_map (Pdf.lookup_direct pdf key) (from_a @ from_c) with
    | x::_ -> Some x
    | [] -> None

let matterhorn_15_003 _ _ pdf =
  let classmap =
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/ClassMap"] with
    | Some c -> c
    | None -> Pdf.Dictionary []
  in
  (* The cells of a table, not counting those of nested tables. *)
  let rec cells (R (_, _, cs)) =
    flatten
      (map
        (function
         | R ("/Table", _, _) -> []
         | R (("/TH" | "/TD") as t, e, _) as c -> (t, e) :: cells c
         | c -> cells c)
        cs)
  in
  let strings = function
    | Some (Pdf.Array a) -> option_map (function Pdf.String s -> Some s | _ -> None) a
    | Some (Pdf.String s) -> [s]
    | _ -> []
  in
  let tables = ref 0 and no_scope_total = ref 0 and missing_ids = ref [] in
  let check_table table =
    let cs = cells table in
    let ths = option_map (function ("/TH", e) -> Some e | _ -> None) cs in
    let tds = option_map (function ("/TD", e) -> Some e | _ -> None) cs in
    let th_ids = option_map (fun e -> match Pdf.lookup_direct pdf "/ID" e with Some (Pdf.String s) -> Some s | _ -> None) ths in
    let headers = flatten (map (fun e -> strings (lookup_attribute pdf classmap "/Headers" e)) tds) in
    let missing = setify (lose (fun h -> mem h th_ids) headers) in
    let organized = headers <> [] && missing = [] in
      if not organized then
        let no_scope = keep (fun e -> lookup_attribute pdf classmap "/Scope" e = None) ths in
          if no_scope <> [] then begin
            incr tables;
            no_scope_total += length no_scope;
            missing_ids := missing @ !missing_ids
          end
  in
  let rec walk (R (t, _, cs) as node) =
    if t = "/Table" then check_table node;
    iter walk cs
  in
    walk (read_raw_st pdf);
    if !tables > 0 then
      merror_str
        (Printf.sprintf "%i <TH> without Scope in %i %s" !no_scope_total !tables (if !tables = 1 then "table" else "tables")
         ^ match setify !missing_ids with
           | [] -> ""
           | ids -> "; Headers name IDs not found on a <TH>: " ^ String.concat " " ids)

(* <Formula> tag is missing an Alt attribute. *)
let matterhorn_17_002 _ st2 pdf =
  let rec check_fm = function
  | E2 ("/Formula", attr, _) ->
      if not (List.mem "/Alt" attr) then merror ()
  | E2 (_, _, cs) -> iter check_fm cs
  in
    check_fm st2

(* Unicode mapping requirements are not met. *)
let matterhorn_17_003 _ _ pdf =
  (* Covered elsewhere, since all text in the PDF must meet these requirements,
     mathematical expressions need not be considered separately. *)
  ()

(* ID entry of the <Note> tag is not present. *)
let matterhorn_19_003 st st2 pdf =
  let rec check_note = function
  | E2 ("/Note", attr, _) ->
      if not (List.mem "/ID" attr) then merror ()
  | E2 (_, _, cs) -> iter check_note cs
  in
    check_note st2

(* ID entry of the <Note> tag is non-unique. *)
let matterhorn_19_004 _ _ pdf =
  let rolemap = rolemap_of pdf in
  let ids =
    option_map
      (fun e ->
         match struct_type pdf rolemap e, Pdf.lookup_direct pdf "/ID" e with
         | "/Note", Some (Pdf.String s) -> Some s
         | _ -> None)
      (struct_elems pdf)
  in
    if length (setify_large ids) < length ids then merror ()

(* Name entry is missing or has an empty string as its value in an Optional
   Content Configuration Dictionary in the Configs entry in the OCProperties
   entry in the Catalog dictionary. *)
let matterhorn_20_001 _ _ pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/OCProperties"; "/Configs"] with
  | Some (Pdf.Array occds) ->
      iter (function x -> match Pdf.lookup_direct pdf "/Name" x with None | Some (Pdf.String "") -> merror () | _ -> ()) occds
  | _ -> ()

(* Name entry is missing or has an empty string as its value in an Optional
   Content Configuration Dictionary that is the value of the D entry in the
   OCProperties entry in the Catalog dictionary. *)
let matterhorn_20_002 _ _ pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/OCProperties"; "/D"],
        Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/OCProperties"; "/D"; "/Name"]
  with
  | Some _, Some (Pdf.String "") -> merror_str "empty string"
  | Some _, None -> merror_str "not present"
  | _ -> ()

(* An AS entry appears in an Optional Content Configuration Dictionary. *)
let matterhorn_20_003 _ _ pdf =
  begin match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/OCProperties"; "/D"; "/AS"] with
  | Some _ -> merror ()
  | _ -> ()
  end;
  begin match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/OCProperties"; "/Configs"] with
  | Some (Pdf.Array occds) ->
      iter (function x -> match Pdf.lookup_direct pdf "/AS" x with Some _ -> merror () | _ -> ()) occds
  | _ -> ()
  end

(* The file specification dictionary for an embedded file does not contain F
   and UF entries. *)
let matterhorn_21_001 _ _ pdf =
  let from_nametree =
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/Names"; "/EmbeddedFiles"] with
    | Some embeddedfiles -> map snd (Pdf.contents_of_nametree pdf embeddedfiles)
    | _ -> []
  in
  let from_annots =
    option_map
      (fun x ->
         if x.Pdfannot.subtype = Pdfannot.FileAttachment
           then Pdf.lookup_direct pdf "/FS" x.Pdfannot.annotrest
           else None)
      (flatten (map (Pdfannot.annotations_of_page pdf) (Pdfpage.pages_of_pagetree pdf)))
  in
  if
    List.exists
      (fun x ->
         match Pdf.lookup_direct pdf "/F" x, Pdf.lookup_direct pdf "/UF" x with
         | Some _, Some _ -> false
         | _ -> true)
      (from_nametree @ from_annots)
  then
    merror ()

(* File contains the dynamicRender element with value “required”. *)
(* The decoded bytes of a stream, without altering the stream in the PDF. *)
let decoded_stream_bytes pdf stream =
  match Pdf.direct pdf stream with
  | Pdf.Stream r ->
      let copy = Pdf.Stream (ref !r) in
        Pdfcodec.decode_pdfstream_until_unknown pdf copy;
        begin match copy with
        | Pdf.Stream {contents = (d, Pdf.Got b)} when Pdf.lookup_direct pdf "/Filter" d = None -> Some b
        | _ -> None
        end
  | _ -> None

(* The XFA entry is either an array of packet names and streams, from which we
   need the config packet, or a single stream containing the whole XDP
   document. *)
let matterhorn_25_001 _ _ pdf =
  let rec contains_required_dynamicRender = function
    | Cpdfmetadata.E (((_, "dynamicRender"), _), [Cpdfmetadata.D d]) when String.trim d = "required" -> true
    | Cpdfmetadata.E (_, children) -> List.exists contains_required_dynamicRender children
    | Cpdfmetadata.D _ -> false
  in
  let check stream =
    match decoded_stream_bytes pdf stream with
    | Some xml ->
        let _, tree = Cpdfmetadata.xmltree_of_bytes xml in
          if contains_required_dynamicRender tree then merror ()
    | None -> ()
  in
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/AcroForm"; "/XFA"] with
    | Some (Pdf.Array xfa) ->
        iter (function (Pdf.String "config", x) -> check x | _ -> ()) (pairs xfa)
    | Some (Pdf.Stream _ as s) -> check s
    | _ -> ()

(* The file is encrypted but does not contain a P entry in its encryption
   dictionary. *)
let matterhorn_26_001 _ _ pdf = ()
  (* Would already have failed at this point, because CamlPDF does not allow
  the decryption of a file with no /P. So this is never reported. A file without
  a /P is simply reported as malformed upon reading. *)

(* The file is encrypted and does contain a P entry but the 10th bit position
   of the P entry is false. *)
let matterhorn_26_002 _ _ pdf =
  match pdf.Pdf.saved_encryption with
  | None -> ()
  | Some {Pdf.from_get_encryption_values = (_, _, _, p, _, _, _)} ->
      if mem Pdfcrypt.NoExtract (Pdfcrypt.banlist_of_p p) then merror ()

let read_parent_tree pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/ParentTree"] with
  | Some t -> Pdftree.read_number_tree pdf t
  | None -> [] 

(* All annotation dictionaries on all pages. *)
let page_annotations pdf =
  flatten
    (map
      (fun page ->
         match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
         | Some (Pdf.Array annots) -> map (Pdf.direct pdf) annots
         | _ -> [])
      (Pdfpage.pages_of_pagetree pdf))

(* The crop box of each page (following inheritance, and defaulting to the
   media box), paired with that page's annotations. *)
let annotations_with_cropbox pdf =
  let rec inherited obj key =
    match Pdf.lookup_direct pdf key obj with
    | Some x -> Some x
    | None ->
        match Pdf.lookup_direct pdf "/Parent" obj with
        | Some p when p <> obj -> inherited p key
        | _ -> None
  in
    map2
      (fun objnum page ->
         let pageobj = Pdf.lookup_obj pdf objnum in
         let box =
           match inherited pageobj "/CropBox" with
           | Some b -> b
           | None -> page.Pdfpage.mediabox
         in
         let annots =
           match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
           | Some (Pdf.Array annots) -> map (Pdf.direct pdf) annots
           | _ -> []
         in
           (box, annots))
      (Pdf.page_reference_numbers pdf)
      (Pdfpage.pages_of_pagetree pdf)

(* True if an annotation's /Rect lies wholly outside a box. *)
let outside_box pdf box annot =
  match Pdf.lookup_direct pdf "/Rect" annot with
  | Some r ->
      begin try
        let ax0, ay0, ax1, ay1 = Pdf.parse_rectangle pdf r in
        let bx0, by0, bx1, by1 = Pdf.parse_rectangle pdf box in
        let ax0, ax1 = fmin ax0 ax1, fmax ax0 ax1 and ay0, ay1 = fmin ay0 ay1, fmax ay0 ay1 in
        let bx0, bx1 = fmin bx0 bx1, fmax bx0 bx1 and by0, by1 = fmin by0 by1, fmax by0 by1 in
          ax1 <= bx0 || ax0 >= bx1 || ay1 <= by0 || ay0 >= by1
      with _ -> false
      end
  | None -> false

let annotation_subtype pdf annot =
  match Pdf.lookup_direct pdf "/Subtype" annot with Some (Pdf.Name n) -> n | _ -> ""

(* The structure element which is the parent of an annotation, found by its
   /StructParent entry in the parent tree. *)
let struct_parent pdf parent_tree annot =
  match Pdf.lookup_direct pdf "/StructParent" annot with
  | Some (Pdf.Integer i) -> List.assoc_opt (string_of_int i) parent_tree
  | _ -> None

let is_hidden pdf annot =
  match Pdf.lookup_direct pdf "/F" annot with
  | Some (Pdf.Integer f) -> f land 2 <> 0
  | _ -> false

(* An annotation, other than of subtype Widget, Link and PrinterMark, is not a
   direct child of an <Annot> structure element. Popup annotations are also
   exempt: they are not part of the logical structure. Hidden annotations, and
   those outside the CropBox, are exempt from all of clause 7.18.1 (see 28-004
   below). *)
let matterhorn_28_002 _ _ pdf =
  let parent_tree = read_parent_tree pdf in
  let rolemap = rolemap_of pdf in
  let bad =
    option_map
      (fun (box, annot) ->
         match annotation_subtype pdf annot with
         | "/Widget" | "/Link" | "/PrinterMark" | "/Popup" -> None
         | _ when is_hidden pdf annot || outside_box pdf box annot -> None
         | subtype ->
             match struct_parent pdf parent_tree annot with
             | Some d when struct_type pdf rolemap d = "/Annot" -> None
             | _ -> Some subtype)
      (flatten (map (fun (box, annots) -> map (fun a -> (box, a)) annots) (annotations_with_cropbox pdf)))
  in
    if bad <> [] then merror_str (String.concat " " (setify bad))

(* An annotation, other than of subtype Widget, does not have a Contents entry
   and does not have an alternative description (in the form of an Alt entry in
   the enclosing structure element). "The requirements of this clause shall not
   apply to annotations whose hidden flag is set or whose rectangle is outside
   the CropBox or whose Subtype is Popup." *)
let matterhorn_28_004 _ _ pdf =
  let parent_tree = read_parent_tree pdf in
  let bad =
    option_map
      (fun (box, annot) ->
         match annotation_subtype pdf annot with
         | "/Widget" | "/Popup" -> None
         | _ when is_hidden pdf annot || outside_box pdf box annot -> None
         | subtype ->
             match Pdf.lookup_direct pdf "/Contents" annot with
             | Some _ -> None
             | None ->
                 match Pdf.lookup_direct pdf "/StructParent" annot with
                 | None -> None (* Ok, since not part of structure tree. *)
                 | Some _ ->
                     match struct_parent pdf parent_tree annot with
                     | Some d when Pdf.lookup_direct pdf "/Alt" d <> None -> None
                     | _ -> Some subtype)
      (flatten (map (fun (box, annots) -> map (fun a -> (box, a)) annots) (annotations_with_cropbox pdf)))
  in
    if bad <> [] then merror_str (String.concat " " (setify bad))

(* A form field does not have a TU entry and does not have an alternative
   description (in the form of an Alt entry in the enclosing structure
   element). We start from each widget annotation. Its field is the widget
   itself, if field and widget are merged (it has a /T), or else its /Parent.
   The /Alt is looked for on the structure element enclosing the widget. *)
let matterhorn_28_005 _ _ pdf =
  let parent_tree = read_parent_tree pdf in
  let bad =
    option_map
      (fun widget ->
         let field =
           match Pdf.lookup_direct pdf "/T" widget, Pdf.lookup_direct pdf "/Parent" widget with
           | None, Some parent -> parent
           | _ -> widget
         in
           match Pdf.lookup_direct pdf "/TU" field with
           | Some _ -> None
           | None ->
               let name =
                 match Pdf.lookup_direct pdf "/T" field with
                 | Some (Pdf.String s) -> (try Pdftext.utf8_of_pdfdocstring s with _ -> "(unreadable name)")
                 | _ -> "(unnamed)"
               in
                 match struct_parent pdf parent_tree widget with
                 | Some d when Pdf.lookup_direct pdf "/Alt" d <> None -> None
                 | _ -> Some name)
      (keep (fun a -> annotation_subtype pdf a = "/Widget") (page_annotations pdf))
  in
    if bad <> [] then merror_str (String.concat ", " (setify bad))

(* An annotation with subtype undefined in ISO 32000 does not meet 7.18.1. *)
(* We check the name directly rather than using Pdfannot, which reads a Popup
   with no /Parent as Unknown, and does not know /Redact. *)
let iso32000_1_annotation_subtypes =
  ["/Text"; "/Link"; "/FreeText"; "/Line"; "/Square"; "/Circle"; "/Polygon";
   "/PolyLine"; "/Highlight"; "/Underline"; "/Squiggly"; "/StrikeOut";
   "/Stamp"; "/Caret"; "/Ink"; "/Popup"; "/FileAttachment"; "/Sound";
   "/Movie"; "/Widget"; "/Screen"; "/PrinterMark"; "/TrapNet"; "/Watermark";
   "/3D"; "/Redact"]

let matterhorn_28_006 _ _ pdf =
  let bad =
    lose
      (fun s -> mem s iso32000_1_annotation_subtypes)
      (map (annotation_subtype pdf) (page_annotations pdf))
  in
    if bad <> [] then merror_str (String.concat " " (setify bad))

(* An annotation of subtype TrapNet exists. *)
let matterhorn_28_007 _ _ pdf =
  if
    List.exists
      (fun x -> x.Pdfannot.subtype = Pdfannot.TrapNet)
      (flatten (map (Pdfannot.annotations_of_page pdf) (Pdfpage.pages_of_pagetree pdf)))
  then
    merror ()

(* A page containing an annotation does not contain a Tabs entry *)
let matterhorn_28_008 _ _ pdf =
  if
    List.exists
      (fun p ->
         Pdfannot.annotations_of_page pdf p <> [] && Pdf.lookup_direct pdf "/Tabs" p.Pdfpage.rest = None)
      (Pdfpage.pages_of_pagetree pdf)
  then
    merror ()

(* A page containing an annotation has a Tabs entry with a value other than S.
 *)
let matterhorn_28_009 _ _ pdf =
  if
    List.exists
      (fun p ->
         Pdfannot.annotations_of_page pdf p <> [] &&
         Pdf.lookup_direct pdf "/Tabs" p.Pdfpage.rest <> None && (* already covered by 28_008 above. *)
         Pdf.lookup_direct pdf "/Tabs" p.Pdfpage.rest <> Some (Pdf.Name "/S"))
      (Pdfpage.pages_of_pagetree pdf)
  then
    merror ()

(* A widget annotation is not nested within a <Form> tag. *)
let matterhorn_28_010 _ _ pdf =
  let parent_tree = read_parent_tree pdf in
  let rolemap = rolemap_of pdf in
    iter
      (fun o ->
         if annotation_subtype pdf o = "/Widget" then
           match Pdf.lookup_direct pdf "/StructParent" o, struct_parent pdf parent_tree o with
           | None, _ -> merror_str "not in structure tree"
           | _, None -> merror_str "not found in parent tree"
           | _, Some d -> if struct_type pdf rolemap d <> "/Form" then merror_str "type is not form")
      (page_annotations pdf)

(* A link annotation is not nested within a <Link> tag. *)
let matterhorn_28_011 _ _ pdf =
  let parent_tree = read_parent_tree pdf in
  let rolemap = rolemap_of pdf in
    iter
      (fun o ->
         if annotation_subtype pdf o = "/Link" then
           match Pdf.lookup_direct pdf "/StructParent" o, struct_parent pdf parent_tree o with
           | None, _ -> merror_str "not in structure tree"
           | _, None -> merror_str "not found in parent tree"
           | _, Some d -> if struct_type pdf rolemap d <> "/Link" then merror_str "type is not link")
      (page_annotations pdf)

(* A link annotation does not include an alternate description in its Contents
   entry. *)
let matterhorn_28_012 _ _ pdf =
  if
    List.exists
      (fun x -> x.Pdfannot.subtype = Pdfannot.Link && x.Pdfannot.annot_contents = None )
      (flatten (map (Pdfannot.annotations_of_page pdf) (Pdfpage.pages_of_pagetree pdf)))
  then
    merror ()

(* CT entry is missing from the media clip data dictionary. *)
let matterhorn_28_014 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Type" o, Pdf.lookup_direct pdf "/S" o, Pdf.lookup_direct pdf "/CT" o with
       | Some (Pdf.Name "/MediaClip"), Some (Pdf.Name "/MCD"), None -> merror ()
       | _ -> ())
    pdf

(* Alt entry is missing from the media clip data dictionary. *)
let matterhorn_28_015 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Type" o, Pdf.lookup_direct pdf "/S" o, Pdf.lookup_direct pdf "/Alt" o with
       | Some (Pdf.Name "/MediaClip"), Some (Pdf.Name "/MCD"), None -> merror ()
       | _ -> ())
    pdf

(* File attachment annotations do not conform to 7.11. *)
let matterhorn_28_016 _ _ pdf =
  (* Covered by 21_001 above *)
  ()

(* A PrinterMark annotation is included in the logical structure. *)
let matterhorn_28_017 _ _ pdf =
  Pdf.objiter
    (fun _ o -> match Pdf.lookup_direct pdf "/Subtype" o, Pdf.lookup_direct pdf "/StructParent" o with
     | Some (Pdf.Name "/PrinterMark"), Some _ -> merror ()
     | _ -> ())
    pdf

(* The appearance stream of a PrinterMark annotation is not marked as Artifact.
 *)
let matterhorn_28_018 _ _ pdf =
  let annotations =
    map
      (Pdf.lookup_obj pdf)
      (Pdf.objselect (fun o -> match Pdf.lookup_direct pdf "/Subtype" o with Some (Pdf.Name "/PrinterMark") -> true | _ -> false) pdf)
  in
  let form_xobjects =
    let ns = option_map (fun a -> Pdf.lookup_chain pdf a ["/AP"; "/N"]) annotations in
      flatten
        (map
           (function Pdf.Dictionary d -> (map (Pdf.direct pdf) (map snd d)) | x -> [x])
           ns)
  in
  (* Return the real operations which are not inside an artifact. *)
  let rec outside_artifact acc stack = function
    | [] -> rev acc
    | (Pdfops.Op_BMC _ | Pdfops.Op_BDC _ as op)::t -> outside_artifact acc (classify_mc pdf op::stack) t
    | Pdfops.Op_EMC::t -> outside_artifact acc (match stack with [] -> [] | _::r -> r) t
    | h::t ->
        if mem Artifact stack || not (op_is_real h)
          then outside_artifact acc stack t
          else outside_artifact (h::acc) stack t
  in
  iter
    (fun stream ->
       let ops = parse_with_properties pdf (form_xobject_resources pdf stream) [stream] in
       let naked = filter_clipping_operations [] (rev (outside_artifact [] [] ops)) in
         if List.exists op_is_real naked then merror ())
    form_xobjects

(* A reference XObject is present. *)
let matterhorn_30_001 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o, Pdf.lookup_direct pdf "/Ref" o with
       | Some (Pdf.Name "/Form"), Some _ -> merror ()
       | _ -> ())
    pdf

(* Form XObject contains MCIDs and is referenced more than once. We count the
   Do operators which invoke each form XObject, from pages and from other form
   XObjects, resolving each name in the resources of the stream which uses it.
   This does not alter the PDF (inherited page resources are resolved by
   Pdfpage.pages_of_pagetree). *)
let matterhorn_30_002 _ _ pdf =
  let xobj_objnums = form_xobject_numbers pdf in
  let contains_mcid n =
    let obj = Pdf.lookup_obj pdf n in
    let ops = parse_with_properties pdf (form_xobject_resources pdf obj) [obj] in
      List.exists (function Pdfops.Op_BDC (_, d) -> Pdf.lookup_direct pdf "/MCID" d <> None | _ -> false) ops
  in
  let containing_mcids = keep contains_mcid xobj_objnums in
  if containing_mcids <> [] then
    let counts = Hashtbl.create 16 in
    let count_dos resources ops =
      iter
        (function
         | Pdfops.Op_Do name ->
             begin match Pdf.lookup_direct pdf "/XObject" resources with
             | Some (Pdf.Dictionary d) ->
                 begin match lookup name d with
                 | Some (Pdf.Indirect i) when mem i containing_mcids ->
                     Hashtbl.replace counts i (1 + try Hashtbl.find counts i with Not_found -> 0)
                 | _ -> ()
                 end
             | _ -> ()
             end
         | _ -> ())
        ops
    in
      iter
        (fun page -> count_dos page.Pdfpage.resources (Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content))
        (Pdfpage.pages_of_pagetree pdf);
      iter
        (fun n ->
           let obj = Pdf.lookup_obj pdf n in
           let resources = form_xobject_resources pdf obj in
             count_dos resources (Pdfops.parse_operators pdf resources [obj]))
        xobj_objnums;
      let multiple = Hashtbl.fold (fun i c a -> if c > 1 then i::a else a) counts [] in
        if multiple <> [] then
          merror_str (String.concat " " (map (fun i -> "object " ^ string_of_int i) (sort compare multiple)))

(* For each Type 0 font whose encoding is an embedded CMap (a stream), call [f]
   with the CIDSystemInfo dictionaries of the CMap and of the descendant CID
   font. A predefined CMap (a name) has no CIDSystemInfo in the file, and
   Identity-H and Identity-V are names, so are excluded too. *)
let iter_embedded_cmap_type0 pdf f =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o, Pdf.lookup_direct pdf "/Encoding" o with
       | Some (Pdf.Name "/Type0"), Some (Pdf.Stream _ as cmap) ->
           let info x = match Pdf.lookup_direct pdf "/CIDSystemInfo" x with Some i -> i | None -> Pdf.Dictionary [] in
           let font_info =
             match Pdf.lookup_chain pdf o ["/DescendantFonts"; "/[0]"] with
             | Some df -> info df
             | None -> Pdf.Dictionary []
           in
             f (info cmap) font_info
       | _ -> ())
    pdf

(* A Type 0 font dictionary with encoding other than Identity-H and Identity-V
   has values for Registry in both CIDSystemInfo dictionaries that are not
   identical. *)
let matterhorn_31_001 _ _ pdf =
  iter_embedded_cmap_type0 pdf
    (fun cmap_info font_info ->
       if Pdf.lookup_direct pdf "/Registry" cmap_info <> Pdf.lookup_direct pdf "/Registry" font_info then merror ())

(* A Type 0 font dictionary with encoding other than Identity-H and Identity-V
   has values for Ordering in both CIDSystemInfo dictionaries that are not
   identical. *)
let matterhorn_31_002 _ _ pdf =
  iter_embedded_cmap_type0 pdf
    (fun cmap_info font_info ->
       if Pdf.lookup_direct pdf "/Ordering" cmap_info <> Pdf.lookup_direct pdf "/Ordering" font_info then merror ())

(* A Type 0 font dictionary with encoding other than Identity-H and Identity-V
   has a value for Supplement in the CIDSystemInfo dictionary of the CID font
   that is less than the value for Supplement in the CIDSystemInfo dictionary
   of the CMap. *)
let matterhorn_31_003 _ _ pdf =
  iter_embedded_cmap_type0 pdf
    (fun cmap_info font_info ->
       match Pdf.lookup_direct pdf "/Supplement" cmap_info, Pdf.lookup_direct pdf "/Supplement" font_info with
       | Some (Pdf.Integer c), Some (Pdf.Integer f) when f < c ->
           merror_str (Printf.sprintf "CID font %i < CMap %i" f c)
       | _ -> ())

(* A Type 2 CID font contains neither a stream nor the name Identity as the
   value of the CIDToGIDMap entry. *)
let matterhorn_31_004 _ _ pdf =
  Pdf.objiter
    (fun _ n ->
       match Pdf.lookup_direct pdf "/Subtype" n with
       | Some (Pdf.Name "/CIDFontType2") ->
           begin match Pdf.lookup_direct pdf "/CIDToGIDMap" n with
           | Some (Pdf.Name "/Identity" | Pdf.Stream _) -> ()
           | None -> () (* Reported by 31-005 *)
           | _ -> merror_str (Pdfwrite.string_of_pdf n)
           end
       | _ -> ())
    pdf

(* A Type 2 CID font does not contain a CIDToGIDMap entry. *)
let matterhorn_31_005 _ _ pdf =
  Pdf.objiter
    (fun _ n ->
       match Pdf.lookup_direct pdf "/Subtype" n with
       | Some (Pdf.Name "/CIDFontType2") ->
           begin match Pdf.lookup_direct pdf "/CIDToGIDMap" n with
           | Some _ -> ()
           | _ -> merror ()
           end
       | _ -> ())
    pdf

(* A CMap is neither listed as described in ISO 32000-1:2008, 9.7.5.2, Table
   118 nor is it embedded. *)
let matterhorn_31_006 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
     match Pdf.lookup_direct pdf "/Subtype" o with
     | Some (Pdf.Name "/Type0") ->
         begin match Pdf.lookup_direct pdf "/Encoding" o with
         | Some (Pdf.Name n) when not (List.mem n cmap_names) -> merror_str n
         | _ -> ()
         end
     | _ -> ())
    pdf

(* The WMode entry in a CMap dictionary is not identical to the WMode value in
the CMap stream. *)
let matterhorn_31_007 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/WMode" o with
       | Some (Pdf.Integer fromdict) ->
           if (Pdfcmap.parse_encoding pdf o).Pdfcmap.wmode <> fromdict then merror ()
       | _ -> ())
    pdf

(* A CMap references another CMap which is not listed in ISO 32000-1:2008,
   9.7.5.2, Table 118. *)
(* Both the /UseCMap entry of a CMap stream's dictionary and the usecmap
   operator inside the CMap must name a predefined CMap. An embedded CMap (a
   stream) is not allowed. *)
let matterhorn_31_008 _ _ pdf =
  (* Find the name operand of each usecmap operator in the CMap program. *)
  let usecmap_names bytes =
    let text = Pdfio.string_of_bytes bytes in
    let names = ref [] in
    let rec index_from i =
      if i + 7 > String.length text then None
      else if String.sub text i 7 = "usecmap" then Some i
      else index_from (i + 1)
    in
    let rec find from =
      match index_from from with
      | None -> ()
      | Some i ->
          let j = ref (i - 1) in
            while !j >= 0 && (text.[!j] = ' ' || text.[!j] = '\n' || text.[!j] = '\r' || text.[!j] = '\t') do decr j done;
            let e = !j + 1 in
              while !j >= 0 && text.[!j] <> '/' && not (mem text.[!j] [' '; '\n'; '\r'; '\t']) do decr j done;
              if !j >= 0 && text.[!j] = '/' then names := String.sub text !j (e - !j) :: !names;
              find (i + 7)
    in
      find 0;
      !names
  in
  let bad = ref [] in
    Pdf.objiter
      (fun _ o ->
        begin match Pdf.lookup_direct pdf "/UseCMap" o with
        | Some (Pdf.Name n) when not (List.mem n cmap_names) -> bad := n :: !bad
        | Some (Pdf.Stream _) -> bad := "embedded CMap" :: !bad
        | _ -> ()
        end;
        match o, Pdf.lookup_direct pdf "/Type" o with
        | Pdf.Stream _, Some (Pdf.Name "/CMap") ->
            begin match decoded_stream_bytes pdf o with
            | Some b -> iter (fun n -> if not (List.mem n cmap_names) then bad := n :: !bad) (usecmap_names b)
            | None -> ()
            end
        | _ -> ())
      pdf;
    if !bad <> [] then merror_str (String.concat " " (setify !bad))

(* For a font used by text intended to be rendered the font program is not
   embedded. We walk the content of each page, the form XObjects it draws, and
   the normal appearance streams of its annotations, keeping track of the
   current font (from Tf, or the /Font entry of an ExtGState) and the text
   rendering mode, which are saved and restored by q and Q. A font is reported
   if text is shown in it with a rendering mode other than 3 (invisible). Mode
   7 paints nothing either, but adds the glyph outlines to the clipping path,
   so the font program is still needed. Type 3 fonts need no font program. *)
let matterhorn_31_009 _ _ pdf =
  let embedded font =
    let font =
      match Pdf.lookup_direct pdf "/Subtype" font with
      | Some (Pdf.Name "/Type0") ->
          begin match Pdf.lookup_chain pdf font ["/DescendantFonts"; "/[0]"] with Some d -> d | None -> font end
      | _ -> font
    in
      Pdf.lookup_direct pdf "/Subtype" font = Some (Pdf.Name "/Type3") ||
      match Pdf.lookup_direct pdf "/FontDescriptor" font with
      | Some fd -> List.exists (fun k -> Pdf.lookup_direct pdf k fd <> None) ["/FontFile"; "/FontFile2"; "/FontFile3"]
      | None -> false
  in
  let found = ref [] in
  let report pagenum name font =
    let n k = match Pdf.lookup_direct pdf k font with Some (Pdf.Name n) -> n | _ -> "" in
    let encoding = match Pdf.lookup_direct pdf "/Encoding" font with Some (Pdf.Name n) -> n | _ -> "Built-in" in
    let entry = Printf.sprintf "%i %s %s %s %s" pagenum name (n "/Subtype") (n "/BaseFont") encoding in
      if not (mem entry !found) then found := entry :: !found
  in
  (* The state is (current font as (name, font dictionary), rendering mode). *)
  let rec walk pagenum resources initial visiting ops =
    let rec go ((font, tr) as st) saved = function
      | [] -> ()
      | Pdfops.Op_q::t -> go st (st::saved) t
      | Pdfops.Op_Q::t -> (match saved with s::r -> go s r t | [] -> go st [] t)
      | Pdfops.Op_Tf (name, _)::t ->
          let f = match Pdf.lookup_chain pdf resources ["/Font"; name] with Some f -> Some (name, f) | None -> None in
            go (f, tr) saved t
      | Pdfops.Op_Tr mode::t -> go (font, mode) saved t
      | Pdfops.Op_gs name::t ->
          let font =
            match Pdf.lookup_chain pdf resources ["/ExtGState"; name; "/Font"] with
            | Some (Pdf.Array (f::_)) -> Some (name ^ " (ExtGState font)", Pdf.direct pdf f)
            | _ -> font
          in
            go (font, tr) saved t
      | (Pdfops.Op_Tj _ | Pdfops.Op_TJ _ | Pdfops.Op_' _ | Pdfops.Op_'' _)::t ->
          begin match font with
          | Some (name, f) when tr <> 3 && not (embedded f) -> report pagenum name f
          | _ -> ()
          end;
          go st saved t
      | Pdfops.Op_Do name::t ->
          begin match Pdf.lookup_direct pdf "/XObject" resources with
          | Some (Pdf.Dictionary xobjs) ->
              begin match lookup name xobjs with
              | Some (Pdf.Indirect i) when not (mem i visiting) ->
                  let xobj = Pdf.lookup_obj pdf i in
                    if Pdf.lookup_direct pdf "/Subtype" xobj = Some (Pdf.Name "/Form") then
                      let res = match Pdf.lookup_direct pdf "/Resources" xobj with Some r -> r | None -> resources in
                        walk pagenum res st (i::visiting) (Pdfops.parse_operators pdf res [xobj])
              | _ -> ()
              end
          | _ -> ()
          end;
          go st saved t
      | _::t -> go st saved t
    in
      go initial [] ops
  in
  let appearance_streams page =
    match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
    | Some (Pdf.Array annots) ->
        flatten
          (map
            (fun a ->
               match Pdf.lookup_chain pdf a ["/AP"; "/N"] with
               | Some (Pdf.Stream _ as s) -> [s]
               | Some (Pdf.Dictionary d) -> keep (function Pdf.Stream _ -> true | _ -> false) (map (fun (_, x) -> Pdf.direct pdf x) d)
               | _ -> [])
            annots)
    | _ -> []
  in
    iter2
      (fun pagenum page ->
         walk pagenum page.Pdfpage.resources (None, 0) []
           (Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content);
         iter
           (fun ap ->
              let res = match Pdf.lookup_direct pdf "/Resources" ap with Some r -> r | None -> Pdf.Dictionary [] in
                walk pagenum res (None, 0) [] (Pdfops.parse_operators pdf res [ap]))
           (appearance_streams page))
      (ilist 1 (Pdfpage.endpage pdf))
      (Pdfpage.pages_of_pagetree pdf);
    if !found <> [] then
      raise (MatterhornError (`List (map (fun s -> `String s) (rev !found))))

(* For a font used by text the font program is embedded but it does not contain
   glyphs for all of the glyphs referenced by the text used for rendering. *)
let matterhorn_31_011 _ _ pdf =
  unimpl ()

(* The FontDescriptor dictionary of an embedded Type 1 font contains a CharSet
   string, but at least one of the glyphs present in the font program is not
   listed in the CharSet string. *)
let matterhorn_31_012 _ _ pdf =
  unimpl ()

(* The FontDescriptor dictionary of an embedded Type 1 font contains a CharSet
   string, but at least one of the glyphs listed in the CharSet string is not
   present in the font program. *)
let matterhorn_31_013 _ _ pdf =
  unimpl ()

(* The FontDescriptor dictionary of an embedded CID font contains a CIDSet
   string, but at least one of the glyphs present in the font program is not
   listed in the CIDSet string. *)
let matterhorn_31_014 _ _ pdf =
  unimpl ()

(* The FontDescriptor dictionary of an embedded CID font contains a CIDSet
   string, but at least one of the glyphs listed in the CIDSet string is not
   present in the font program. *)
let matterhorn_31_015 _ _ pdf =
  unimpl ()

(* For one or more glyphs, the glyph width information in the font dictionary
   and in the embedded font program differ by more than 1/1000 unit. *)
let matterhorn_31_016 _ _ pdf =
  unimpl ()

let is_non_symbolic pdf o =
  match Pdf.lookup_direct pdf "/FontDescriptor" o with
  | Some fd ->
      begin match Pdf.lookup_direct pdf "/Flags" fd with
      | Some (Pdf.Integer i) -> not (i land 0b100 > 0)
      | _ -> true
      end
  | None -> true 

let truetype_fontfile pdf o =
  match Pdf.lookup_chain pdf o ["/FontDescriptor"; "/FontFile2"] with
  | Some (Pdf.Stream s) ->
      Pdfcodec.decode_pdfstream_until_unknown pdf (Pdf.Stream s);
      begin match s with
      | {contents = (_, Pdf.Got bs)} -> Some bs
      | _ -> None
      end
  | _ -> None

(* A non-symbolic TrueType font is used for rendering, but none of the cmap
   entries in the embedded font program is a non-symbolic cmap. *)
let matterhorn_31_017 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           if is_non_symbolic pdf o then
             let fontfile = truetype_fontfile pdf o in
               if fontfile = None then () else
                 let cmaps = Cpdftruetype.cmaps (unopt fontfile) in
                   (* At least one must be a non-symbolic cmap: (3, 1) Microsoft
                      Unicode or (1, 0) Macintosh Roman. *)
                   if cmaps = [] then merror_str "no cmap could be read from the embedded font program" else
                   if not (mem (3, 1) cmaps || mem (1, 0) cmaps) then
                     merror_str
                       ("cmaps found: " ^ String.concat " " (map (fun (a, b) -> Printf.sprintf "(%i, %i)" a b) cmaps))
       | _ -> ())
    pdf

(* A non-symbolic TrueType font is used for rendering, but for at least one
   glyph to be rendered the glyph cannot be looked up by any of the
   non-symbolic cmap entries in the embedded font program. *)
let matterhorn_31_018 _ _ pdf =
  unimpl ()

(* The font dictionary for a non-symbolic TrueType font does not contain an
   Encoding entry. *)
let matterhorn_31_019 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           begin match is_non_symbolic pdf o, Pdf.lookup_direct pdf "/Encoding" o with
           | true, None -> merror ()
           | _ -> ()
           end
       | _ -> ())
    pdf

(* The font dictionary for a non-symbolic TrueType font contains an Encoding
   dictionary which does not contain a BaseEncoding entry. *)
let matterhorn_31_020 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           begin match is_non_symbolic pdf o, Pdf.lookup_direct pdf "/Encoding" o with
           | true, Some ((Pdf.Dictionary _) as d) ->
               begin match Pdf.lookup_direct pdf "/BaseEncoding" d with
               | None -> merror ()
               | Some _ -> ()
               end
           | _ -> ()
           end
       | _ -> ())
    pdf

(* The value for either the Encoding entry or the BaseEncoding entry in the
   Encoding dictionary in a non-symbolic TrueType font dictionary is neither
   MacRomanEncoding nor WinAnsiEncoding. *)
let matterhorn_31_021 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           begin match is_non_symbolic pdf o, Pdf.lookup_direct pdf "/Encoding" o with
           | true, Some (Pdf.Name ("/MacRomanEncoding" | "/WinAnsiEncoding")) -> ()
           | true, Some (Pdf.Name _) -> merror ()
           | true, Some ((Pdf.Dictionary _) as d) ->
               begin match Pdf.lookup_direct pdf "/BaseEncoding" d with
               | Some (Pdf.Name ("/MacRomanEncoding" | "/WinAnsiEncoding")) -> ()
               | Some x -> merror_str (Pdfwrite.string_of_pdf x)
               | _ -> ()
               end
           | _ -> ()
           end
       | _ -> ())
    pdf

(* The Differences array in the Encoding entry in a non-symbolic TrueType font
   dictionary contains one or more glyph names which are not listed in the
   Adobe Glyph List. *)
let matterhorn_31_022 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           begin match is_non_symbolic pdf o, Pdf.lookup_direct pdf "/Encoding" o with
           | true, Some d ->
               begin match Pdf.lookup_direct pdf "/Differences" d with
               | Some (Pdf.Array a) ->
                   let names = option_map (function Pdf.Name n -> Some n | _ -> None) (map (Pdf.direct pdf) a) in
                     iter (fun n -> if n <> "/.notdef" && not (agl_name n) then merror_str n) names
               | _ -> ()
               end
           | _ -> ()
           end
       | _ -> ())
    pdf
 
(* The Differences array is present in the Encoding entry in a non-symbolic
   TrueType font dictionary but the embedded font program does not contain a
   (3,1) Microsoft Unicode cmap. *)
let matterhorn_31_023 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o, Pdf.lookup_chain pdf o ["/Encoding"; "/Differences"] with
       | Some (Pdf.Name "/TrueType"), Some _ ->
           if is_non_symbolic pdf o then
             let fontfile = truetype_fontfile pdf o in
               if fontfile = None then () else
                 let cmaps = Cpdftruetype.cmaps (unopt fontfile) in
                   if mem (3, 1) cmaps then () else merror ()
           else
             ()
       | _ -> ())
    pdf

(* The Encoding entry is present in the font dictionary for a symbolic TrueType
   font. *)
let matterhorn_31_024 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           begin match is_non_symbolic pdf o, Pdf.lookup_direct pdf "/Encoding" o with
           | false, Some _ -> merror ()
           | _ -> ()
           end
       | _ -> ())
    pdf

(* The embedded font program for a symbolic TrueType font contains no cmap. *)
let matterhorn_31_025 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           if not (is_non_symbolic pdf o) then
             let fontfile = truetype_fontfile pdf o in
               if fontfile = None then () else
                 let cmaps = Cpdftruetype.cmaps (unopt fontfile) in
                   (*iter (fun (x, y) -> Printf.printf "%i, %i\n" x y) cmaps;*)
                   if cmaps = [] then merror ()
           else
             ()
       | _ -> ())
    pdf

(* The embedded font program for a symbolic TrueType font contains more than
   one cmap, but none of the cmap entries is a (3,0) Microsoft Symbol cmap. *)
let matterhorn_31_026 _ _ pdf =
  Pdf.objiter
    (fun _ o ->
       match Pdf.lookup_direct pdf "/Subtype" o with
       | Some (Pdf.Name "/TrueType") ->
           if not (is_non_symbolic pdf o) then
             let fontfile = truetype_fontfile pdf o in
               if fontfile = None then () else
                 let cmaps = Cpdftruetype.cmaps (unopt fontfile) in
                   (*iter (fun (x, y) -> Printf.printf "%i, %i\n" x y) cmaps;*)
                   if length cmaps > 1 && not (mem (3, 0) cmaps) then merror ()
           else
             ()
       | _ -> ())
    pdf

(* A font dictionary does not contain the ToUnicode entry and none of the
   following is true: the font uses MacRomanEncoding, MacExpertEncoding or
   WinAnsiEncoding; the font is a Type 1 or Type 3 font and the glyph names of
   the glyphs referenced are all contained in the Adobe Glyph List or the set
   of named characters in the Symbol font, as defined in ISO 32000-1:2008,
   Annex D; the font is a Type 0 font, and its descendant CIDFont uses
   Adobe-GB1, Adobe-CNS1, Adobe-Japan1 or Adobe-Korea1 character collections;
   the font is a non-symbolic TrueType font. *)
let matterhorn_31_027 _ _ pdf =
  (* The glyphs referenced by Type 1 and Type 3 fonts depend upon the text, and
     those in a built-in encoding upon the font program, so for those we check
     only that any Differences array uses known names, and skip the font if
     it has no Differences. *)
  let c1 o =
    match Pdf.lookup_direct pdf "/Encoding" o with
    | Some (Pdf.Name ("/MacRomanEncoding" | "/MacExpertEncoding" | "/WinAnsiEncoding")) -> true
    | _ -> false
  in
  (* Return the unknown glyph names in the Differences array, if any. *)
  let c2 o =
    match Pdf.lookup_chain pdf o ["/Encoding"; "/Differences"] with
    | Some (Pdf.Array a) ->
        option_map
          (* .notdef is not in the glyph list, but its use is the concern of 31-030. *)
          (function Pdf.Name n when n <> "/.notdef" && not (agl_name n) -> Some n | _ -> None)
          (map (Pdf.direct pdf) a)
    | _ -> [] (* Cannot check without the font program. *)
  in
  let c3 o =
    match Pdf.lookup_chain pdf o ["/DescendantFonts"; "/[0]"; "/CIDSystemInfo"] with
    | Some cidinfo ->
        begin match Pdf.lookup_direct pdf "/Registry" cidinfo, Pdf.lookup_direct pdf "/Ordering" cidinfo with
        | Some (Pdf.String "Adobe"), Some (Pdf.String ("GB1" | "CNS1" | "Japan1" | "Korea1")) -> true
        | _ -> false
        end
    | _ -> false
  in
  let c4 o = is_non_symbolic pdf o in
  let bad = ref [] in
    Pdf.objiter
      (fun _ o ->
         match Pdf.lookup_direct pdf "/Type" o, Pdf.lookup_direct pdf "/ToUnicode" o with
         | Some (Pdf.Name "/Font"), None when not (c1 o) ->
             let name =
               match Pdf.lookup_direct pdf "/BaseFont" o with
               | Some (Pdf.Name n) -> n
               | _ -> match Pdf.lookup_direct pdf "/Subtype" o with Some (Pdf.Name n) -> n | _ -> "(unknown)"
             in
             let problem =
               match Pdf.lookup_direct pdf "/Subtype" o with
               | Some (Pdf.Name ("/CIDFontType0" | "/CIDFontType2")) -> None (* Checked via their Type 0 font *)
               | Some (Pdf.Name ("/Type1" | "/MMType1" | "/Type3")) ->
                   begin match c2 o with
                   | [] -> None
                   | names -> Some (name ^ " (glyph names " ^ String.concat " " (setify names) ^ ")")
                   end
               | Some (Pdf.Name "/Type0") -> if c3 o then None else Some name
               | Some (Pdf.Name "/TrueType") -> if c4 o then None else Some (name ^ " (symbolic)")
               | _ -> Some name
             in
               begin match problem with Some p -> bad := p :: !bad | None -> () end
         | _ -> ())
      pdf;
    if !bad <> [] then merror_str (String.concat ", " (setify !bad))

let all_tounicodes pdf = 
  let tus = ref [] in
    Pdf.objiter
      (fun _ o ->
        match Pdf.indirect_number pdf "/ToUnicode" o with
        | Some i -> tus := i::!tus
        | None -> ())
      pdf;
      (setify !tus)

(* True if any ToUnicode value contains the BMP non-surrogate codepoint [n].
   We scan the UTF-16BE code units directly rather than decoding, so that
   malformed values (e.g lone surrogates, which arise from Tesseract's
   <0000> <FFFF> <0000> bfrange) do not cause an error. Since [n] is not a
   surrogate, it can occur as a code unit only if it occurs as a codepoint. *)
let check_unicode tu n =
  let has_unit s =
    let rec loop i =
      i + 1 < String.length s &&
      ((Char.code s.[i] lsl 8) lor Char.code s.[i + 1] = n || loop (i + 2))
    in
      loop 0
  in
    List.exists (fun (_, s) -> has_unit s) tu

(* One or more Unicode values specified in the ToUnicode CMap are zero (0). *)
let matterhorn_31_028 _ _ pdf =
  iter
    (fun i ->
      let tu = Pdfcmap.parse_tounicode pdf (Pdf.lookup_obj pdf i) in
        if check_unicode tu 0 then merror ())
    (all_tounicodes pdf)

(* One or more Unicode values specified in the ToUnicode CMap are equal to
   either U+FEFF or U+FFFE. *)
let matterhorn_31_029 _ _ pdf =
  iter
    (fun i ->
      let tu = Pdfcmap.parse_tounicode pdf (Pdf.lookup_obj pdf i) in
        if check_unicode tu 0xFEFF || check_unicode tu 0xFFFE then merror ())
    (all_tounicodes pdf)

(* One or more characters used in text showing operators reference the .notdef
   glyph. *)
let matterhorn_31_030 _ _ pdf =
  unimpl ()

(* Natural language checks 11-002 to 11-006. A non-empty /Lang in the
   Catalog determines the language of everything, so each passes if it is
   present. Otherwise, each looks for a language where its text lives. *)
(* A Catalog /Lang which is present but empty means the language is unknown,
   so counts as no /Lang. *)
let catalog_lang pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/Lang"] with
  | Some (Pdf.String s) -> s <> ""
  | _ -> false

let has_lang pdf o =
  match Pdf.lookup_direct pdf "/Lang" o with Some (Pdf.String s) -> s <> "" | _ -> false

(* True if a structure element, or one of its ancestors via /P, has a /Lang. *)
let lang_in_ancestors pdf elem =
  let rec up n elem =
    n > 0 &&
    (has_lang pdf elem ||
     match Pdf.lookup_direct pdf "/P" elem with
     | Some p when p <> elem -> up (n - 1) p
     | _ -> false)
  in
    up 1000 elem

(* Natural language for text in page content cannot be determined. Without a
   Catalog /Lang, each text-showing operator in page content (and in form
   XObjects drawn by it), other than in an artifact, must be inside marked
   content whose property list has a /Lang, or belong (by its MCID) to a
   structure element which, or one of whose ancestors, has a /Lang. *)
let matterhorn_11_001 _ _ pdf =
  if not (catalog_lang pdf) then
    let parent_tree = read_parent_tree pdf in
    (* Does the structure element for this MCID, given the StructParents of
       the page or form XObject, have a language? *)
    let mcid_lang structparents mcid =
      match structparents with
      | None -> false
      | Some sp ->
          match List.assoc_opt (string_of_int sp) parent_tree with
          | Some elems ->
              begin match Pdf.direct pdf elems with
              | Pdf.Array a when mcid >= 0 && mcid < length a -> lang_in_ancestors pdf (List.nth a mcid)
              | _ -> false
              end
          | None -> false
    in
    let structparents_of o =
      match Pdf.lookup_direct pdf "/StructParents" o with Some (Pdf.Integer i) -> Some i | _ -> None
    in
    let bad_ops = ref 0 and bad_pages = ref [] in
    (* Each marked content frame is (in artifact, has language). [outer] is the
       state inherited from the content which drew a form XObject. *)
    let rec walk pagenum structparents resources outer visiting ops =
      let state stack = (fst outer || List.exists fst stack, snd outer || List.exists snd stack) in
      let rec go stack = function
        | [] -> ()
        | (Pdfops.Op_BMC _ | Pdfops.Op_BDC _ as op)::t ->
            let artifact = classify_mc pdf op = Artifact in
            let lang =
              match op with
              | Pdfops.Op_BDC (_, props) ->
                  has_lang pdf props ||
                  begin match Pdf.lookup_direct pdf "/MCID" props with
                  | Some (Pdf.Integer m) -> mcid_lang structparents m
                  | _ -> false
                  end
              | _ -> false
            in
              go ((artifact, lang)::stack) t
        | Pdfops.Op_EMC::t -> go (match stack with [] -> [] | _::r -> r) t
        | (Pdfops.Op_Tj _ | Pdfops.Op_TJ _ | Pdfops.Op_' _ | Pdfops.Op_'' _)::t ->
            let in_artifact, has_language = state stack in
              if not (in_artifact || has_language) then begin
                incr bad_ops;
                if not (mem pagenum !bad_pages) then bad_pages := pagenum :: !bad_pages
              end;
              go stack t
        | Pdfops.Op_Do name::t ->
            begin match Pdf.lookup_direct pdf "/XObject" resources with
            | Some (Pdf.Dictionary xobjs) ->
                begin match lookup name xobjs with
                | Some (Pdf.Indirect i) when not (mem i visiting) ->
                    let xobj = Pdf.lookup_obj pdf i in
                      if Pdf.lookup_direct pdf "/Subtype" xobj = Some (Pdf.Name "/Form") then
                        let res = match Pdf.lookup_direct pdf "/Resources" xobj with Some r -> r | None -> resources in
                          walk pagenum (structparents_of xobj) res (state stack) (i::visiting)
                            (parse_with_properties pdf res [xobj])
                | _ -> ()
                end
            | _ -> ()
            end;
            go stack t
        | _::t -> go stack t
      in
        go [] ops
    in
      iter2
        (fun pagenum page ->
           walk pagenum (structparents_of page.Pdfpage.rest) page.Pdfpage.resources (false, false) []
             (parse_with_properties pdf page.Pdfpage.resources page.Pdfpage.content))
        (ilist 1 (Pdfpage.endpage pdf))
        (Pdfpage.pages_of_pagetree pdf);
      if !bad_ops > 0 then
        let pages = sort compare !bad_pages in
          merror_str
            (Printf.sprintf "No top-level /Lang, and %i text-showing %s on %i %s (first: page %i) %s no language"
               !bad_ops (if !bad_ops = 1 then "operator" else "operators")
               (length pages) (if length pages = 1 then "page" else "pages") (hd pages)
               (if !bad_ops = 1 then "has" else "have"))

(* Natural language for text in Alt, ActualText and E attributes cannot be
   determined. *)
let matterhorn_11_002 _ _ pdf =
  if not (catalog_lang pdf) then
    let bad =
      keep
        (fun e ->
           List.exists (fun k -> Pdf.lookup_direct pdf k e <> None) ["/Alt"; "/ActualText"; "/E"]
           && not (lang_in_ancestors pdf e))
        (struct_elems pdf)
    in
      if bad <> [] then merror_str (Printf.sprintf "%i structure elements" (length bad))

(* Natural language in the Outline entries cannot be determined. Outline items
   have no /Lang of their own. *)
let matterhorn_11_003 _ _ pdf =
  if not (catalog_lang pdf) then
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/Outlines"; "/First"] with
    | Some _ -> merror ()
    | None -> ()

(* Natural language in the Contents entry for annotations cannot be determined.
 *)
let matterhorn_11_004 _ _ pdf =
  if not (catalog_lang pdf) then
    let parent_tree = read_parent_tree pdf in
    let bad =
      keep
        (fun a ->
           Pdf.lookup_direct pdf "/Contents" a <> None &&
           match struct_parent pdf parent_tree a with
           | Some e -> not (lang_in_ancestors pdf e)
           | None -> true)
        (page_annotations pdf)
    in
      if bad <> [] then merror_str (String.concat " " (setify (map (annotation_subtype pdf) bad)))

(* Natural language in the TU entry for form fields cannot be determined. *)
let matterhorn_11_005 _ _ pdf =
  if not (catalog_lang pdf) then
    let parent_tree = read_parent_tree pdf in
    let bad =
      keep
        (fun w ->
           let field =
             match Pdf.lookup_direct pdf "/T" w, Pdf.lookup_direct pdf "/Parent" w with
             | None, Some parent -> parent
             | _ -> w
           in
             Pdf.lookup_direct pdf "/TU" field <> None &&
             match struct_parent pdf parent_tree w with
             | Some e -> not (lang_in_ancestors pdf e)
             | None -> true)
        (keep (fun a -> annotation_subtype pdf a = "/Widget") (page_annotations pdf))
    in
      if bad <> [] then merror_str (Printf.sprintf "%i fields" (length bad))

(* Natural language for document metadata cannot be determined. Without a
   Catalog /Lang, the metadata must give a language with xml:lang (other than
   x-default) somewhere. *)
let matterhorn_11_006 _ _ pdf =
  if not (catalog_lang pdf) then
    match Cpdfmetadata.get_metadata pdf with
    | None -> () (* Reported by 06-001 *)
    | Some metadata ->
        let _, tree = Cpdfmetadata.xmltree_of_bytes metadata in
        let rec has_xml_lang = function
          | Cpdfmetadata.D _ -> false
          | Cpdfmetadata.E ((_, attrs), cs) ->
              List.exists (fun ((ns, n), v) -> ns = Cpdfxmlm.ns_xml && n = "lang" && v <> "" && v <> "x-default") attrs
              || List.exists has_xml_lang cs
        in
          if not (has_xml_lang tree) then merror ()

let matterhorn =
  [("01-003", "Content marked as Artifact is present inside tagged content.", "UA1:7.1-1", matterhorn_01_003);
   ("01-004", "Tagged content is present inside content marked as Artifact.", "UA1:7.1-1", matterhorn_01_004);
   ("01-005", "Content is neither marked as Artifact nor tagged as real content.", "UA1:7.1-2", matterhorn_01_005);
   ("01-007", "Suspects entry has a value of true.", "UA1:7.1-11", matterhorn_01_007);
   ("02-001", "One or more non-standard tag’s mapping does not terminate with a standard type.", "UA1:7.1-3", matterhorn_02_001);
   ("02-003", "A circular mapping exists.", "UA1:7.1-3", matterhorn_02_003);
   ("02-004", "One or more standard types are remapped.", "UA1:7.1-4", matterhorn_02_004);
   ("06-001", "Document does not contain an XMP metadata stream", "UA1:7.1-8", matterhorn_06_001);
   ("06-002", "The XMP metadata stream in the Catalog dictionary does not include the PDF/UA identifier.", "UA1:5", matterhorn_06_002);
   ("06-003", "XMP metadata stream does not contain dc:title", "UA1:7.1-8", matterhorn_06_003);
   ("07-001", "ViewerPreferences dictionary of the Catalog dictionary does not contain a DisplayDocTitle entry", "UA1:7.1-9", matterhorn_07_001);
   ("07-002", "ViewerPreferences dictionary of the Catalog dictionary contains a DisplayDocTitle entry with a value of false", "UA1:7.1-9", matterhorn_07_002);
   ("09-004", "A table-related structure element is used in a way that does not conform to the syntax defined in ISO 32000-1, Table 337.", "UA1:7.2-1", matterhorn_09_004);
   ("09-005", "A list-related structure element is used in a way that does not conform to Table 336 in ISO 32000-1.", "UA1:7.2-1", matterhorn_09_005);
   ("09-006", "A TOC-related structure element is used in a way that does not conform to Table 333 in ISO 32000-1.", "UA1:7.2-1", matterhorn_09_006);
   ("09-007", "A Ruby-related structure element is used in a way that does not conform to Table 338 in ISO 32000-1.", "UA1:7.2-1", matterhorn_09_007);
   ("09-008", "A Warichu-related structure element is used in a way that does not conform to Table 338 in ISO 32000-1.", "UA1:7.2-1", matterhorn_09_008);
   ("10-001", "Character code cannot be mapped to Unicode.", "UA1:7.2-2", matterhorn_10_001);
   ("11-001", "Natural language for text in page content cannot be determined.", "UA1:7.2-3", matterhorn_11_001);
   ("11-002", "Natural language for text in Alt, ActualText and E attributes cannot be determined.", "UA1:7.2-3", matterhorn_11_002);
   ("11-003", "Natural language in the Outline entries cannot be determined.", "UA1:7.2-3", matterhorn_11_003);
   ("11-004", "Natural language in the Contents entry for annotations cannot be determined.", "UA1:7.2-3", matterhorn_11_004);
   ("11-005", "Natural language in the TU entry for form fields cannot be determined.", "UA1:7.2-3", matterhorn_11_005);
   ("11-006", "Natural language for document metadata cannot be determined.", "UA1:7.2-3", matterhorn_11_006);
   ("13-004", "<Figure> tag alternative or replacement text missing.", "UA1:7.3-3", matterhorn_13_004);
   ("14-002", "Does use numbered headings, but the first heading tag is not <H1>.", "UA1:7.4.2-1", matterhorn_14_002);
   ("14-003", "Numbered heading levels in descending sequence are skipped (Example: <H3> follows directly after <H1>).", "UA1:7.4.2-1", matterhorn_14_003);
   ("14-006", "A node contains more than one <H> tag.", "UA1:7.4.4-1", matterhorn_14_006);
   ("14-007", "Document uses both <H> and <H#> tags.", "UA1:7.4.4-3", matterhorn_14_007);
   ("15-003", "In a table not organized with Headers attributes and IDs, a <TH> cell does not contain a Scope attribute.", "UA1:7.5-2", matterhorn_15_003);
   ("17-002", "<Formula> tag is missing an Alt attribute.", "UA1:7.7-1", matterhorn_17_002);
   ("17-003", "Unicode mapping requirements are not met.", "UA1:7.7-2", matterhorn_17_003);
   ("19-003", "ID entry of the <Note> tag is not present.", "UA1:7.9-2", matterhorn_19_003);
   ("19-004", "ID entry of the <Note> tag is non-unique.", "UA1:7.9-2", matterhorn_19_004);
   ("20-001", "Name entry is missing or has an empty string as its value in an Optional Content Configuration Dictionary in the Configs entry in the OCProperties entry in the Catalog dictionary.", "UA1:7.10-1", matterhorn_20_001);
   ("20-002", "Name entry is missing or has an empty string as its value in an Optional Content Configuration Dictionary that is the value of the D entry in the OCProperties entry in the Catalog dictionary.", "UA1:7.10-1", matterhorn_20_002);
   ("20-003", "An AS entry appears in an Optional Content Configuration Dictionary.", "UA1:7.10-2", matterhorn_20_003);
   ("21-001", "The file specification dictionary for an embedded file does not contain F and UF entries.", "UA1:7.11-1", matterhorn_21_001);
   ("25-001", "File contains the dynamicRender element with value “required”.", "UA1:7.15-1", matterhorn_25_001);
   ("26-001", "The file is encrypted but does not contain a P entry in its encryption dictionary.", "UA1:7.16-1", matterhorn_26_001);
   ("26-002", "The file is encrypted and does contain a P entry but the 10th bit position of the P entry is false.", "UA1:7.16-1", matterhorn_26_002);
   ("28-002", "An annotation, other than of subtype Widget, Link and PrinterMark, is not a direct child of an <Annot> structure element.", "UA1:7.18.1-2", matterhorn_28_002);
   ("28-004", "An annotation, other than of subtype Widget, does not have a Contents entry and does not have an alternative description (in the form of an Alt entry in the enclosing structure element).", "UA1:7.18.1-4", matterhorn_28_004);
   ("28-005", "A form field does not have a TU entry and does not have an alternative description (in the form of an Alt entry in the enclosing structure element).", "UA1:7.18.1-4", matterhorn_28_005);
   ("28-006", "An annotation with subtype undefined in ISO 32000 does not meet 7.18.1.", "UA1:7.18.2-1", matterhorn_28_006);
   ("28-007", "An annotation of subtype TrapNet exists.", "UA1:7.18.2-2", matterhorn_28_007);
   ("28-008", "A page containing an annotation does not contain a Tabs entry", "UA1:7.18.3-1", matterhorn_28_008);
   ("28-009", "A page containing an annotation has a Tabs entry with a value other than S.", "UA1:7.18.3-1", matterhorn_28_009);
   ("28-010", "A widget annotation is not nested within a <Form> tag.", "UA1:7.18.4-1", matterhorn_28_010);
   ("28-011", "A link annotation is not nested within a <Link> tag.", "UA1:7.18.5-1", matterhorn_28_011);
   ("28-012", "A link annotation does not include an alternate description in its Contents entry.", "UA1:7.18.5-2", matterhorn_28_012);
   ("28-014", "CT entry is missing from the media clip data dictionary.", "UA1:7.18.6.2-1", matterhorn_28_014);
   ("28-015", "Alt entry is missing from the media clip data dictionary.", "UA1:7.18.6.2-1", matterhorn_28_015);
   ("28-016", "File attachment annotations do not conform to 7.11.", "UA1:7.18.7-1", matterhorn_28_016);
   ("28-017", "A PrinterMark annotation is included in the logical structure.", "UA1:7.18.8-1", matterhorn_28_017);
   ("28-018", "The appearance stream of a PrinterMark annotation is not marked as Artifact.", "UA1:7.18.8-2", matterhorn_28_018);
   ("30-001", "A reference XObject is present.", "UA1:7.20-1", matterhorn_30_001);
   ("30-002", "Form XObject contains MCIDs and is referenced more than once.", "UA1:7.20-2",  matterhorn_30_002);
   ("31-001", "A Type 0 font dictionary with encoding other than Identity-H and Identity-V has values for Registry in both CIDSystemInfo dictionaries that are not identical.", "UA1:7.21.3.1-1", matterhorn_31_001);
   ("31-002", "A Type 0 font dictionary with encoding other than Identity-H and Identity-V has values for Ordering in both CIDSystemInfo dictionaries that are not identical.", "UA1:7.21.3.1-1", matterhorn_31_002);
   ("31-003", "A Type 0 font dictionary with encoding other than Identity-H and Identity-V has a value for Supplement in the CIDSystemInfo dictionary of the CID font that is less than the value for Supplement in the CIDSystemInfo dictionary of the CMap.", "UA1:7.21.3.1-1", matterhorn_31_003);
   ("31-004", "A Type 2 CID font contains neither a stream nor the name Identity as the value of the CIDToGIDMap entry.", "UA1:7.21.3.2-1", matterhorn_31_004);
   ("31-005", "A Type 2 CID font does not contain a CIDToGIDMap entry.", "UA1:7.21.3.2-1", matterhorn_31_005);
   ("31-006", "A CMap is neither listed as described in ISO 32000- 1:2008, 9.7.5.2, Table 118 nor is it embedded.", "UA1:7.21.3.3-1", matterhorn_31_006);
   ("31-007", "The WMode entry in a CMap dictionary is not identical to the WMode value in the CMap stream.", "UA1:7.21.3.3-1", matterhorn_31_007);
   ("31-008", "A CMap references another CMap which is not listed in ISO 32000-1:2008, 9.7.5.2, Table 118.", "UA1:7.21.3.3-2", matterhorn_31_008);
   ("31-009", "For a font used by text intended to be rendered the font program is not embedded.", "UA1:7.21.4.1-1", matterhorn_31_009);
   ("31-011", "For a font used by text the font program is embedded but it does not contain glyphs for all of the glyphs referenced by the text used for rendering.", "UA1:7.21.4.1-3", matterhorn_31_011);
   ("31-012", "The FontDescriptor dictionary of an embedded Type 1 font contains a CharSet string, but at least one of the glyphs present in the font program is not listed in the CharSet string.", "UA1:7.21.4.2-1", matterhorn_31_012);
   ("31-013", "The FontDescriptor dictionary of an embedded Type 1 font contains a CharSet string, but at least one of the glyphs listed in the CharSet string is not present in the font program.", "UA1:7.21.4.2-2", matterhorn_31_013);
   ("31-014", "The FontDescriptor dictionary of an embedded CID font contains a CIDSet string, but at least one of the glyphs present in the font program is not listed in the CIDSet string.", "UA1:7.21.4.2-3", matterhorn_31_014);
   ("31-015", "The FontDescriptor dictionary of an embedded CID font contains a CIDSet string, but at least one of the glyphs listed in the CIDSet string is not present in the font program.", "UA1:7.21.4.2-4", matterhorn_31_015);
   ("31-016", "For one or more glyphs, the glyph width information in the font dictionary and in the embedded font program differ by more than 1/1000 unit.", "UA1:7.21.5-1", matterhorn_31_016);
   ("31-017", "A non-symbolic TrueType font is used for rendering, but none of the cmap entries in the embedded font program is a non-symbolic cmap.", "UA1:7.21.6-1", matterhorn_31_017);
   ("31-018", "A non-symbolic TrueType font is used for rendering, but for at least one glyph to be rendered the glyph cannot be looked up by any of the non-symbolic cmap entries in the embedded font program.", "UA1:7.21.6-2", matterhorn_31_018);
   ("31-019", "The font dictionary for a non-symbolic TrueType font does not contain an Encoding entry.", "UA1:7.21.6-3", matterhorn_31_019);
   ("31-020", "The font dictionary for a non-symbolic TrueType font contains an Encoding dictionary which does not contain a BaseEncoding entry.", "UA1:7.21.6-4", matterhorn_31_020);
   ("31-021", "The value for either the Encoding entry or the BaseEncoding entry in the Encoding dictionary in a non-symbolic TrueType font dictionary is neither MacRomanEncoding nor WinAnsiEncoding.", "UA1:7.21.6-5", matterhorn_31_021);
   ("31-022", "The Differences array in the Encoding entry in a non-symbolic TrueType font dictionary contains one or more glyph names which are not listed in the Adobe Glyph List.", "UA1:7.21.6-6", matterhorn_31_022);
   ("31-023", "The Differences array is present in the Encoding entry in a non-symbolic TrueType font dictionary but the embedded font program does not contain a (3,1) Microsoft Unicode cmap.", "UA1:7.21.6-7", matterhorn_31_023);
   ("31-024", "The Encoding entry is present in the font dictionary for a symbolic TrueType font.", "UA1:7.21.6-8", matterhorn_31_024);
   ("31-025", "The embedded font program for a symbolic TrueType font contains no cmap.", "UA1:7.21.6-9", matterhorn_31_025);
   ("31-026", "The embedded font program for a symbolic TrueType font contains more than one cmap, but none of the cmap entries is a (3,0) Microsoft Symbol cmap.", "UA1:7.21.6-10", matterhorn_31_026);
   ("31-027", "A font dictionary does not contain the ToUnicode entry and none of the following is true: the font uses MacRomanEncoding, MacExpertEncoding or WinAnsiEncoding; the font is a Type 1 or Type 3 font and the glyph names of the glyphs referenced are all contained in the Adobe Glyph List or the set of named characters in the Symbol font, as defined in ISO 32000-1:2008, Annex D; the font is a Type 0 font, and its descendant CIDFont uses Adobe-GB1, Adobe-CNS1, Adobe-Japan1 or Adobe-Korea1 character collections; the font is a non-symbolic TrueType font.", "UA1:7.21.7-1", matterhorn_31_027);
   ("31-028", "One or more Unicode values specified in the ToUnicode CMap are zero (0).", "UA1:7.21.7-2", matterhorn_31_028);
   ("31-029", "One or more Unicode values specified in the ToUnicode CMap are equal to either U+FEFF or U+FFFE.", "UA1:7.21.7-3", matterhorn_31_029);
   ("31-030", "One or more characters used in text showing operators reference the .notdef glyph.", "UA1:7.21.8-1", matterhorn_31_030);
  ]

(* The tests which need the structure tree. *)
let structure_tests =
  ["02-001"; "09-004"; "09-005"; "09-006"; "09-007"; "09-008"; "13-004"; "14-002";
   "14-003"; "14-006"; "14-007"; "15-003"; "17-002"; "19-003"]

let test_matterhorn pdf testname =
  let tests =
    match testname with
    | "" -> matterhorn
    | n -> 
        match keep (fun (n', _, _, _) -> n' = n) matterhorn with
        | [] -> error "test not found"
        | [t] -> [t]
        | _ -> error "duplicate test"
  in
  (* A circularity in the role map prevents all structure checks, so we do it first at stop if it fails. *)
  let circularity_error =
    try matterhorn_02_003 0 0 pdf; [] with
      MatterhornError (`String s) ->
        [("02-003", "A circular mapping exists.", "UA1:7.1-3", `String s)]
  in
  if circularity_error <> [] then circularity_error else
    (* If the structure tree cannot be read, we still run the tests which do
       not need it, and report each of those which do as incomplete. *)
    let st2, st_error =
      try read_st2 pdf, None with
      | Pdf.PDFError s | Cpdferror.SoftError s | Cpdferror.HardError s -> E2 ("/StructTreeRoot", [], []), Some s
      | e -> E2 ("/StructTreeRoot", [], []), Some (Printexc.to_string e)
    in
    let st = st_of_st2 st2 in
      option_map
        (fun (name, error, section, test) ->
          match st_error with
          | Some s when mem name structure_tests ->
              Some (name, "Incomplete", section, `String ("ERROR: could not read structure tree: " ^ s))
          | _ ->
              try test st st2 pdf; None with
               | MatterhornError extra -> Some (name, error, section, extra)
               | MatterhornUnimplemented -> None
               | e -> Some (name, "Incomplete", section, `String ("ERROR: " ^ Printexc.to_string e)))
        tests

let test_matterhorn_print pdf testname =
  iter
    (fun (name, error, section, extra) ->
       Printf.eprintf "%s %s %s %s\n" name section error
       (if extra = `Null then "" else "(" ^ Cpdfyojson.Safe.to_string extra ^ ")"))
    (test_matterhorn pdf testname)

let test_matterhorn_json pdf testname =
  `List
    (map
      (fun (name, error, section, extra) ->
        `Assoc [("name", `String name); ("section", `String section); ("error", `String error); ("extra", extra)])
      (test_matterhorn pdf testname))

let pdfua_marker =
  Cpdfmetadata.(E (((rdf, "Description"), [((rdf, "about"), ""); ((Cpdfxmlm.ns_xmlns, "pdfuaid"), pdfuaid)]), [E (((pdfuaid, "part"), []), [D "1"])])) 

let pdfua2_marker year =
  Cpdfmetadata.(E (((rdf, "Description"), [((rdf, "about"), ""); ((Cpdfxmlm.ns_xmlns, "pdfuaid"), pdfuaid)]), [E (((pdfuaid, "part"), []), [D "2"]);
                                                                                                               E (((pdfuaid, "rev"), []), [D (string_of_int year)])])) 

let rec insert_as_rdf_description fragment = function
  | Cpdfmetadata.E (((_, "RDF"), _) as rdftag, rdfs) ->
      Cpdfmetadata.E (rdftag, fragment::rdfs)
  | Cpdfmetadata.E (((_, "xmpmeta"), _) as xmptag, cs) ->
      Cpdfmetadata.E (xmptag, map (insert_as_rdf_description fragment) cs)
  | _ -> error "insert_as_rdf_description: could not find insertion point."

let rec delete_pdfua_marker tree =
  let is_pdfuaid = function
  | Cpdfmetadata.E (((pdfuaid, ("part" | "rev" | "amd" | "corr")), _), _) when pdfuaid = Cpdfmetadata.pdfuaid -> true
  | _ -> false
  in
  (* The marker may also be given as attributes, e.g pdfuaid:part="1". *)
  let is_pdfuaid_attr ((ns, n), _) =
    ns = Cpdfmetadata.pdfuaid && mem n ["part"; "rev"; "amd"; "corr"]
  in
    match tree with
    | Cpdfmetadata.E (((rdf, "Description"), x), c) when rdf = Cpdfmetadata.rdf ->
        Cpdfmetadata.E (((rdf, "Description"), lose is_pdfuaid_attr x), map delete_pdfua_marker (lose is_pdfuaid c))
    | Cpdfmetadata.E ((n, attrs), children) ->
        Cpdfmetadata.E ((n, attrs), map delete_pdfua_marker children)
    | x -> x

let mark_inner pdfua_marker pdf =
  let pdf2 = if Cpdfmetadata.get_metadata pdf = None then Cpdfmetadata.create_metadata pdf else pdf in
    pdf.Pdf.objects <- pdf2.Pdf.objects;
    pdf.Pdf.trailerdict <- pdf2.Pdf.trailerdict;
    pdf.Pdf.root <- pdf2.Pdf.root;
    match Cpdfmetadata.get_metadata pdf with
    | Some metadata ->
        let dtd, tree = Cpdfmetadata.xmltree_of_bytes metadata in
        let newtree =
          match Cpdfmetadata.get_data_for Cpdfmetadata.pdfuaid "part" tree with
          | Some _ -> insert_as_rdf_description pdfua_marker (delete_pdfua_marker tree)
          | None -> insert_as_rdf_description pdfua_marker tree
        in
          let newbytes = Cpdfmetadata.bytes_of_xmltree (dtd, newtree) in
          let pdf3 = Cpdfmetadata.set_metadata_from_bytes true newbytes pdf in
            pdf.Pdf.objects <- pdf3.Pdf.objects;
            pdf.Pdf.trailerdict <- pdf3.Pdf.trailerdict;
            pdf.Pdf.root <- pdf3.Pdf.root
    | None -> assert false

let mark = mark_inner pdfua_marker

let mark2 year = mark_inner (pdfua2_marker year)

let remove_mark pdf =
  match Cpdfmetadata.get_metadata pdf with
  | Some metadata ->
      let dtd, tree = Cpdfmetadata.xmltree_of_bytes metadata in
      let newtree =
        match Cpdfmetadata.get_data_for Cpdfmetadata.pdfuaid "part" tree with
        | Some _ -> delete_pdfua_marker tree
        | None -> tree
      in
        let newbytes = Cpdfmetadata.bytes_of_xmltree (dtd, newtree) in
        let pdf3 = Cpdfmetadata.set_metadata_from_bytes true newbytes pdf in
          pdf.Pdf.objects <- pdf3.Pdf.objects;
          pdf.Pdf.trailerdict <- pdf3.Pdf.trailerdict;
          pdf.Pdf.root <- pdf3.Pdf.root
  | None -> ()

let extract_struct_tree pdf =
  match Pdf.lookup_obj pdf pdf.Pdf.root with
  | Pdf.Dictionary d ->
      let zero =
        `List [`Int 0;
                `Assoc [("/CPDFJSONformatversion", `Int 1);
                        ("/CPDFJSONpageobjnumbers", `List (map (fun x -> `Int (unopt (Pdfpage.page_object_number pdf x))) (ilist 1 (Pdfpage.endpage pdf))))]]
      in
        begin match lookup "/StructTreeRoot" d with
        | None -> `List [zero]
        | Some x ->
            let objs = Pdf.objects_referenced ["/Pg"; "/Obj"; "/Stm"; "/StmOwn"] [] pdf x in
              `List
                 (zero::map
                    (fun objnum ->
                       let jsonobj =
                         Cpdfjson.json_of_object ~utf8:true ~no_stream_data:false ~parse_content:false pdf (function _ -> ()) (Pdf.lookup_obj pdf objnum)
                       in
                         `List [`Int objnum; jsonobj])
                    objs)
        end
  | _ -> error "extract_struct_tree: no root"

(* Use JSON data to replace objects in a file. Negative objects are new ones,
   we make them positive and renumber them not to clash. Everything else must
   remain unrenumbered. *)
let replace_struct_tree pdf json =
  try
    let rec rewrite_indirects negobjnummap = function
      | Pdf.Indirect i ->
          begin match lookup i negobjnummap with
          | Some x -> Pdf.Indirect x
          | None -> Pdf.Indirect i
          end
      | Pdf.Dictionary d -> Pdf.recurse_dict (rewrite_indirects negobjnummap) d
      | Pdf.Array a -> Pdf.recurse_array (rewrite_indirects negobjnummap) a
      | x -> x
    in
      match json with
      | `List (`List [`Int 0; _]::xs) ->
          let pos, neg = List.partition (function (`List [`Int x; _]) -> x > 0 | _ -> error "structure 1") xs in
          let pos = map (function `List [`Int x; j] -> (x, Cpdfjson.object_of_json j) | _ -> error "structure 2") pos in
          let neg = map (function `List [`Int x; j] -> (x, Cpdfjson.object_of_json j) | _ -> error "structure 3") neg in
          let nextnum = Pdf.objcard pdf + 1 in
          let negobjnummap = if length neg = 0 then [] else map2 (fun n n' -> (n, n')) (map fst neg) (ilist nextnum (nextnum + length neg - 1)) in
          let pos = map (fun (objnum, obj) -> (objnum, rewrite_indirects negobjnummap obj)) pos in
          let neg = map (fun (objnum, obj) -> (objnum, rewrite_indirects negobjnummap obj)) neg in
            iter (Pdf.addobj_given_num pdf) (pos @ neg)
      | _ -> error "Top level JSON wrong. Must be list with 0 first."
  with
    e -> error (Printf.sprintf "replace_struct_tree: %s" (Printexc.to_string e))

let rec remove_empty = function
  E2 (n, attrs, cs) ->
    let cs' = map remove_empty cs in
      E2 (n, attrs, lose (function E2 ("", _, []) -> true | _ -> false) cs')

let rec remove_slashes = function
  E2 (n, attrs, cs) -> E2 ((match n with "" -> "" | n -> implode (tl (explode n))), attrs, map remove_slashes cs)

let print_struct_tree pdf =
  let page_lookup =
    hashtable_of_dictionary (combine (Pdf.page_reference_numbers pdf) (ilist 1 (Pdfpage.endpage pdf)))
  in
  let get_page attrs =
    match option_map (fun x -> match explode x with '_'::more -> Some (implode more) | _ -> None) attrs with
    | [i] -> string_of_int (try Hashtbl.find page_lookup (int_of_string i) with _ -> 0)
    | _ -> "0"
  in
    let st = read_st2 pdf in
      match st with E2 ("/StructTreeRoot", _, []) -> () | _ ->
        flprint
          (Cpdfprinttree.to_string
            ~get_name:(fun (E2 (x, a, _)) -> if int_of_string (get_page a) > 0 then x ^ " (" ^ get_page a ^ ")" else x)
            ~get_children:(fun (E2 (_, _, cs)) -> cs)
            (remove_empty (remove_slashes st)))

let create_pdfua1 title pagesize pages =
  let pdf = Cpdfcreate.blank_document_paper pagesize pages in
  let pdf = Cpdfmetadata.set_pdf_info ~xmp_also:false ~xmp_just_set:false ("/Title", Pdf.String title, 0) pdf in
  let pdf = Cpdfmetadata.create_metadata pdf in
    Cpdfmetadata.set_language pdf "en-US";
    let pdf = Cpdfmetadata.set_viewer_preference ("/DisplayDocTitle", Pdf.Boolean true, 0) pdf in
      Pdf.replace_chain pdf ["/Root"; "/MarkInfo"; "/Marked"] (Pdf.Boolean true);
      Pdf.replace_chain pdf ["/Root"; "/StructTreeRoot"; "/Type"] (Pdf.Name "/StructTreeRoot");
      let pdf = {pdf with Pdf.major = 1; Pdf.minor = 7} in
        mark pdf;
        pdf

let create_pdfua2 title pagesize pages =
  let pdf = Cpdfcreate.blank_document_paper pagesize pages in
  let pdf = Cpdfmetadata.set_pdf_info ~xmp_also:false ~xmp_just_set:false ("/Title", Pdf.String title, 0) pdf in
  let pdf = Cpdfmetadata.create_metadata pdf in
    Cpdfmetadata.set_language pdf "en-US";
    let pdf = Cpdfmetadata.set_viewer_preference ("/DisplayDocTitle", Pdf.Boolean true, 0) pdf in
      Pdf.replace_chain pdf ["/Root"; "/MarkInfo"; "/Marked"] (Pdf.Boolean true);
      Pdf.replace_chain pdf ["/Root"; "/StructTreeRoot"; "/Type"] (Pdf.Name "/StructTreeRoot");
      let pdf = {pdf with Pdf.major = 2; Pdf.minor = 0} in
        mark2 2024 pdf;
        pdf
