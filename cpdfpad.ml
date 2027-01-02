open Pdfutil

(* Padding with blank pages. *)
let insert_after pos page pages =
  let before, after = cleave pages pos in
    before @ [page] @ after

(* Insert many. Positions must be sorted. A single pass: the same result as
inserting each in turn with [insert_after], but linear rather than quadratic. *)
let insert_after_many pages inserts =
  let rec go pos acc pages inserts =
    match inserts, pages with
    | (p, page)::more, _ when p = pos -> go pos (page::acc) pages more
    | _, h::t -> go (pos + 1) (h::acc) t inserts
    | _, [] ->
        if inserts <> [] then raise (Invalid_argument "Pdfutil.cleave: not enough elements");
        rev acc
  in
    go 0 [] pages inserts

(* For each pagenum in the range, increment the count by padsize, and carry on. e.g
insert_after_many_changes 1 0 [2] [1; 2; 3] --> [(1, 1); (2, 2); (3, 4)] *)
let insert_after_many_changes isbefore padsize offset range pagenums =
  let range = hashset_of_list range in
  let rec insert_after_many_changes offset = function
    [] -> []
  | h::t ->
      let inrange = Hashtbl.mem range h in
      let item = (h, h + offset + if isbefore && inrange then 1 else 0) in
        item::insert_after_many_changes (if inrange then offset + padsize else offset) t
  in
    insert_after_many_changes offset pagenums

(* A blank page with the size, rotation and boxes of the given page. Nothing
else is copied: entries such as /StructParents, /AA or /B belong to the
original page alone. *)
let blank_of_page p =
  let boxes =
    match p.Pdfpage.rest with
    | Pdf.Dictionary d ->
        keep
          (fun (k, _) -> mem k ["/CropBox"; "/BleedBox"; "/TrimBox"; "/ArtBox"; "/UserUnit"])
          d
    | _ -> []
  in
    {Pdfpage.content = [];
     Pdfpage.mediabox = p.Pdfpage.mediabox;
     Pdfpage.resources = Pdf.Dictionary [];
     Pdfpage.rotate = p.Pdfpage.rotate;
     Pdfpage.rest = Pdf.Dictionary boxes}

let pad_with_pdf (range : int list) (pdf : Pdf.t) (isbefore : bool) (padfile : Pdf.t) =
  let range = hashset_of_list range in
  let merged =
    Pdfmerge.merge_pdfs
      false false ["a"; "b"] [pdf; padfile] [ilist 1 (Pdfpage.endpage pdf); ilist 1 (Pdfpage.endpage padfile)]
  in
  let original_pages, padpages =
    cleave (Pdfpage.pages_of_pagetree merged) (Pdfpage.endpage pdf) 
  in
    let newpages =
      map
        (fun (pagenum, page) ->
           if Hashtbl.mem range pagenum then
             (if isbefore then padpages @ [page] else [page] @ padpages)
           else
             [page])
        (combine (indx original_pages) original_pages)
    in
      (* FIXME Provide ~changes here? *)
      let padded = Pdfpage.change_pages false merged (flatten newpages) in
        (* The result is [pdf], padded, so it keeps its encryption for
        -recrypt. Merging has lost it. *)
        Cpdfutil.copy_encryption ~from:pdf padded;
        padded

(* NB. Range must be sorted. *)
let pad padwith range pdf isbefore =
  match padwith with
    Some padfile -> pad_with_pdf range pdf isbefore padfile
  | None ->
      let i = if isbefore then 1 else 0 in
      let pages = Pdfpage.pages_of_pagetree pdf in
        let blankpages =
          map blank_of_page (select_many (map (fun n -> n + i) range) pages)
        in
          let pages' = insert_after_many pages (combine range blankpages) in
          let changes =
            insert_after_many_changes
              isbefore 1 0 (map (fun x -> x + i) range) (ilist 1 (length pages))
          in
            Pdfpage.change_pages ~changes true pdf pages'

let padafter ?padwith range pdf =
  let endpage = Pdfpage.endpage pdf in
  let isinpdf n = n >= 1 && n <= endpage in
    if not (fold_left ( && ) true (map isinpdf range)) then
      raise (Failure "padafter: range contains pages not present in pdf");
    pad padwith (sort compare range) pdf false

let padbefore ?padwith range pdf =
  let endpage = Pdfpage.endpage pdf in
  let isinpdf n = n >= 1 && n <= endpage in
    if not (fold_left ( && ) true (map isinpdf range)) then
      raise (Failure "padbefore: range contains pages not present in pdf");
    pad padwith (map pred (sort compare range)) pdf true

let padmultiple n pdf =
  if n = 0 then raise (Pdf.PDFError "padmultiple: multiple must not be zero");
  let neg, n = n < 0, if n < 0 then -n else n in
  let pages = Pdfpage.pages_of_pagetree pdf in
    let len = length pages in
      let pages_to_add = if len / n * n = len then 0 else n - (len mod n) in
        if pages_to_add > 0 then
          (* Blank pages take their size, rotation and boxes from the page
             they sit next to: the first page if padding before, the last if
             after. *)
          let model = if neg then hd pages else select len pages in
          let blankpages = many (blank_of_page model) pages_to_add in
            (* If padding at the beginning, every original page moves along. *)
            let offset = if neg then pages_to_add else 0 in
            let changes = map (fun x -> (x, x + offset)) (ilist 1 (length pages)) in
              Pdfpage.change_pages ~changes true pdf (if neg then blankpages @ pages else pages @ blankpages)
        else
          pdf
