open Pdfutil

let progress = ref false

let progress_line s =
  if !progress then Printf.eprintf "%s\n%!" s

let progress_line_no_end s =
  if !progress then Printf.eprintf "%s%!" s

let progress_page n =
  if !progress then Printf.eprintf "%i%!" n

let progress_endpage () =
  if !progress then Printf.eprintf ".%!"

let progress_done () =
  if !progress then Printf.eprintf "\n%!"

let rec dict_entry_single_object f pdf = function
  | (Pdf.Dictionary d) -> f (Pdf.recurse_dict (dict_entry_single_object f pdf) d)
  | (Pdf.Stream {contents = (Pdf.Dictionary dict, data)}) ->
      f (Pdf.Stream {contents = (Pdf.recurse_dict (dict_entry_single_object f pdf) dict, data)})
  | Pdf.Array a -> Pdf.recurse_array (dict_entry_single_object f pdf) a
  | x -> x

(* FIXME are we sure that functional values can never appear in the equality here? *)
let remove_dict_entry pdf key search =
  let f d =
    match search with
    | None -> Pdf.remove_dict_entry d key
    | Some s ->
        match Pdf.lookup_direct pdf key d with
        | Some v when v = s -> Pdf.remove_dict_entry d key
        | _ -> d
  in
    Pdf.objselfmap (dict_entry_single_object f pdf) pdf;
    pdf.Pdf.trailerdict <- dict_entry_single_object f pdf pdf.Pdf.trailerdict

let replace_dict_entry pdf key value search =
  let f d =
    match search with
    | None -> begin try Pdf.replace_dict_entry d key value with _ -> d end
    | Some s ->
        match Pdf.lookup_direct pdf key d with
        | Some v when v = s -> Pdf.replace_dict_entry d key value
        | _ -> d
  in
    Pdf.objselfmap (dict_entry_single_object f pdf) pdf;
    pdf.Pdf.trailerdict <- dict_entry_single_object f pdf pdf.Pdf.trailerdict

let injectible = function '&' | '|' | '\n' | '`' | '$' -> true | _ -> false

let check_injectible s =
  if List.exists injectible (explode s) then
    begin
      Pdfe.log "Insecure character in path name. Exiting\n";
      exit 2
    end

(* Page label prefixes are PDF text strings, but Pdfpagelabels just joins the
prefix to the number, which is wrong for UTF16BE. So convert the prefix first. *)
let utf8_page_label labels pnum =
  let label = Pdfpagelabels.pagelabel_of_pagenumber pnum labels in
  let prefix =
    match label.Pdfpagelabels.labelprefix with
    | None -> None
    | Some p ->
        try Some (Pdftext.utf8_of_pdfdocstring p) with
          e -> Pdfe.logf "Warning: bad page label prefix: %s\n" (Printexc.to_string e); None
  in
    Pdfpagelabels.pagelabeltext_of_pagenumber
      label.Pdfpagelabels.startpage [{label with Pdfpagelabels.labelprefix = prefix}]

type colour =
  Grey of float
| RGB of float * float * float
| CMYK of float * float * float * float

let colour_op = function
  | RGB (r, g, b) -> Pdfops.Op_rg {Pdfops.red = r; green = g; blue = b}
  | Grey g -> Pdfops.Op_g g
  | CMYK (c, m, y, k) -> Pdfops.Op_k {Pdfops.cyan = c; magenta = m; yellow = y; black = k}

let colour_op_stroke = function
  | RGB (r, g, b) -> Pdfops.Op_RG {Pdfops.red = r; green = g; blue = b}
  | Grey g -> Pdfops.Op_G g
  | CMYK (c, m, y, k) -> Pdfops.Op_K {Pdfops.cyan = c; magenta = m; yellow = y; black = k}

type justification =
  | LeftJustify
  | CentreJustify
  | RightJustify

(* The encryption of a document is keyed in part on its /ID, so both are
copied, for -recrypt to re-encrypt [pdf] as [from] was encrypted. *)
let copy_encryption ~from pdf =
  pdf.Pdf.saved_encryption <- from.Pdf.saved_encryption;
  match Pdf.lookup_direct from "/ID" from.Pdf.trailerdict with
  | Some id -> pdf.Pdf.trailerdict <- Pdf.add_dict_entry pdf.Pdf.trailerdict "/ID" id
  | None -> ()

(* A box of a page, with the defaults of the PDF standard: a missing /CropBox is
the /MediaBox, and a missing /BleedBox, /TrimBox or /ArtBox is the /CropBox (and
so perhaps the /MediaBox). None for any other box which is missing. *)
let rec effective_box pdf page name =
  if name = "/MediaBox" then Some page.Pdfpage.mediabox else
    match Pdf.lookup_direct pdf name page.Pdfpage.rest with
    | Some b -> Some b
    | None ->
        match name with
        | "/CropBox" -> Some page.Pdfpage.mediabox
        | "/BleedBox" | "/TrimBox" | "/ArtBox" -> effective_box pdf page "/CropBox"
        | _ -> None
