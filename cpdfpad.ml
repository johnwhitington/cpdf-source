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
      Pdfpage.change_pages false merged (flatten newpages)

(* NB. Range must be sorted. *)
let pad padwith range pdf isbefore =
  match padwith with
    Some padfile -> pad_with_pdf range pdf isbefore padfile
  | None ->
      let i = if isbefore then 1 else 0 in
      let pages = Pdfpage.pages_of_pagetree pdf in
        let blankpages =
          map
            (fun p ->
               {Pdfpage.content = [];
                Pdfpage.mediabox = p.Pdfpage.mediabox;
                Pdfpage.resources = Pdf.Dictionary [];
                Pdfpage.rotate = p.Pdfpage.rotate;
                Pdfpage.rest = Pdf.remove_dict_entry p.Pdfpage.rest "/Annots"})
            (select_many (map (fun n -> n + i) range) pages)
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
  let neg, n = n < 0, if n < 0 then -n else n in
  let pages = Pdfpage.pages_of_pagetree pdf in
    let len = length pages in
      let pages_to_add = if len / n * n = len then 0 else n - (len mod n) in
        if pages_to_add > 0 then
          let blankpages =
            many
              {Pdfpage.content = [];
               Pdfpage.mediabox = (select len pages).Pdfpage.mediabox;
               Pdfpage.resources = Pdf.Dictionary [];
               Pdfpage.rotate = (select len pages).Pdfpage.rotate;
               Pdfpage.rest = Pdf.Dictionary []}
              pages_to_add
          in
            let changes = map (fun x -> (x, x)) (ilist 1 (length pages)) in
              Pdfpage.change_pages ~changes true pdf (if neg then blankpages @ pages else pages @ blankpages)
        else
          pdf
