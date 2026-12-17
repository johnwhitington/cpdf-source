open Pdfutil

type operation = Remove | Leave | Chop

type detection = Touching | Enclosing | Covering of float

type spec = operation * detection option

type link_spec = LinkLeave | LinkRemovePage | LinkRemoveTouching

type struct_spec = StructLeave | StructRemoveInnermost | StructRemoveContaining | StructRemoveAll

let box_matches ~detection ~invert (minx, miny, maxx, maxy) (Cpdfcontent.Quad (x0, y0, x1, y1, x2, y2, x3, y3)) =
  let area (minx, miny, maxx, maxy) = (maxx -. minx) *. (maxy -. miny) in
  let fi x = if invert then not x else x in
  let bminx, bmaxx, bminy, bmaxy =
    fmin (fmin x0 x1) (fmin x2 x3), fmax (fmax x0 x1) (fmax x2 x3),
    fmin (fmin y0 y1) (fmin y2 y3), fmax (fmax y0 y1) (fmax y2 y3)
  in
  let any_intersection (minx, miny, maxx, maxy) (bminx, bminy, bmaxx, bmaxy) =
    box_overlap_float minx miny maxx maxy bminx bminy bmaxx bmaxy
  in
  let wholly_contained (minx, miny, maxx, maxy) (bminx, bminy, bmaxx, bmaxy) =
    bminx > minx && bmaxx < maxx && bminy > miny && bmaxy < maxy
  in
    fi
      (match detection with
       | Enclosing -> wholly_contained (minx, miny, maxx, maxy) (bminx, bminy, bmaxx, bmaxy)
       | Touching ->
           begin match any_intersection (minx, miny, maxx, maxy) (bminx, bminy, bmaxx, bmaxy) with
           | Some _ -> true
           | None -> false
           end
       | Covering perc ->
           if area (bminx, bminy, bmaxx, bmaxy) = 0. then (* Avoid division by zero below, fall back to touching test. *)
             begin match any_intersection (minx, miny, maxx, maxy) (bminx, bminy, bmaxx, bmaxy) with
             | Some _ -> true
             | None -> false
             end
           else
             match box_overlap_float minx miny maxx maxy bminx bminy bmaxx bmaxy with
             | None -> false
             | Some overlap ->
                 area overlap /. area (bminx, bminy, bmaxx, bmaxy) > (perc /. 100.))

(* Cpdfcontent has annotated with /MP markers where objects have been removed.
   We use these to find the marked content sections which enclose removed
   content, and erase the text-bearing entries (/Alt, /ActualText, /E, /T) from
   their property lists and from the structure elements to which they belong.
   The structure itself is left intact, so PDF/UA compliance is preserved.

   StructRemoveInnermost: the enclosing marked content sections, from the
   innermost outwards, up to and including the first one with an MCID. Its
   structure element.

   StructRemoveContaining: all enclosing marked content sections. Their
   structure elements, and all their ancestors in the structure tree.

   StructRemoveAll: all marked content sections on the page, whether or not
   they enclose removed content. Their structure elements, and all their
   ancestors in the structure tree.

   Form XObjects are processed recursively, using their own /StructParents.
   A form with removed content counts as removed content at the point it is
   drawn (its Do operator), if anything outside it needs processing: for
   StructRemoveInnermost, if no enclosing MCID was found within the form;
   otherwise always. A form with a /StructParent is itself a structure content
   item, enclosing all its content.

   An image with a /StructParent is a structure content item too. Cpdfcontent
   records the /StructParent in the removal marker, since the image may have
   been removed. If it was removed, the now-dangling object reference (OBJR) is
   removed from the structure element (whatever the [struct_spec]).

   PDF/UA requires Figure and Formula structure elements to have alternate or
   replacement text, so for those (and for types role-mapped to them) we
   substitute the placeholder /Alt (Redacted) rather than removing /Alt.

   Finally, Cpdf's own markers are removed, from the page and from forms. *)
let was_removed = function
  | Pdfops.Op_MP ("/CPDF_REMOVED_PATH" | "/CPDF_REMOVED_TEXT" | "/CPDF_CHOPPED_IMAGE" | "/CPDF_REMOVED_IMAGE" | "/CPDF_REMOVED_INLINE_IMAGE")
  | Pdfops.Op_DP (("/CPDF_CHOPPED_IMAGE" | "/CPDF_REMOVED_IMAGE"), _) -> true
  | _ -> false

let strip_cpdf_removal_annotations = lose was_removed

let remove_direct = function
  | Pdf.Dictionary _ as d -> fold_left Pdf.remove_dict_entry d ["/Alt"; "/ActualText"; "/E"; "/T"]
  | x -> x

let read_parent_tree pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/ParentTree"] with
  | Some x -> Pdftree.read_number_tree pdf x
  | None -> []

(* For a page or form dictionary, an array mapping MCID to structure element
   object number. The parent tree array may contain nulls, so we keep
   positions. *)
let structparents pdf parent_tree dict =
  match Pdf.lookup_direct pdf "/StructParents" dict with
  | Some (Pdf.Integer i) ->
      begin match lookup (string_of_int i) (Lazy.force parent_tree) with
      | Some x ->
          begin match Pdf.direct pdf x with
          | Pdf.Array a -> Array.of_list (map (function Pdf.Indirect i -> Some i | _ -> None) a)
          | _ -> [||]
          end
      | None -> [||]
      end
  | _ -> [||]

(* For a form dictionary, or image removal marker, with /StructParent, the
   structure element object number. *)
let structparent pdf parent_tree dict =
  match Pdf.lookup_direct pdf "/StructParent" dict with
  | Some (Pdf.Integer i) ->
      begin match lookup (string_of_int i) (Lazy.force parent_tree) with
      | Some (Pdf.Indirect e) -> Some e
      | _ -> None
      end
  | _ -> None

(* Look up a named resource in a resource chain, innermost first. *)
let lookup_resource pdf chain category name =
  let rec find = function
    | [] -> None
    | r::rs ->
        match Pdf.lookup_direct pdf category r with
        | Some d ->
            begin match Pdf.lookup_direct pdf name d with
            | Some x -> Some (d, x)
            | None -> find rs
            end
        | None -> find rs
  in
    find chain

(* The property list of a BDC operator, which may be inline or named in the
   /Properties resource dictionary. *)
let bdc_properties pdf chain = function
  | Pdf.Name n ->
      begin match lookup_resource pdf chain "/Properties" n with
      | Some (_, d) -> d
      | None -> Pdf.Dictionary []
      end
  | d -> Pdf.direct pdf d

let mcid_of_op pdf chain = function
  | Pdfops.Op_BDC (_, d) ->
      begin match Pdf.lookup_direct pdf "/MCID" (bdc_properties pdf chain d) with
      | Some (Pdf.Integer mcid) -> Some mcid
      | _ -> None
      end
  | _ -> None

(* The standard structure type of a structure element, following the
   /RoleMap. *)
let standard_type pdf o =
  let rolemap = Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/RoleMap"] in
  let rec resolve seen n =
    if mem n seen then n else
      match rolemap with
      | Some rm ->
          begin match Pdf.lookup_direct pdf n rm with
          | Some (Pdf.Name n') -> resolve (n::seen) n'
          | _ -> n
          end
      | None -> n
  in
    match Pdf.lookup_direct pdf "/S" o with
    | Some (Pdf.Name n) -> Some (resolve [] n)
    | _ -> None

(* Erase text from a structure element. PDF/UA requires Figure and Formula
   elements to have alternate or replacement text, so if they had either, we
   substitute a placeholder /Alt. *)
let erase_struct_elem pdf o =
  let erased = remove_direct o in
    match standard_type pdf o with
    | Some ("/Figure" | "/Formula")
        when Pdf.lookup_direct pdf "/Alt" o <> None || Pdf.lookup_direct pdf "/ActualText" o <> None ->
          Pdf.add_dict_entry erased "/Alt" (Pdf.String "Redacted")
    | _ -> erased

(* Erase text from a structure element and, if [ancestors], from all its
   ancestors in the structure tree. *)
let process_struct_elem pdf ~ancestors visited objnum =
  let rec process objnum =
    if not (Hashtbl.mem visited objnum) then
      begin
        Hashtbl.add visited objnum ();
        let o = Pdf.lookup_obj pdf objnum in
          match Pdf.lookup_direct pdf "/Type" o with
          | Some (Pdf.Name "/StructTreeRoot") -> ()
          | _ ->
              Pdf.addobj_given_num pdf (objnum, erase_struct_elem pdf o);
              if ancestors then
                match Pdf.indirect_number pdf "/P" o with
                | Some p -> process p
                | None -> ()
      end
  in
    process objnum

(* Remove object references (OBJR) whose object has been removed from the /K
   of a structure element. *)
let remove_dangling_objrs pdf objnum =
  let dangling o =
    match Pdf.direct pdf o with
    | Pdf.Dictionary _ as d when Pdf.lookup_direct pdf "/Type" d = Some (Pdf.Name "/OBJR") ->
        begin match Pdf.lookup_direct pdf "/Obj" d with None | Some Pdf.Null -> true | _ -> false end
    | _ -> false
  in
  let o = Pdf.lookup_obj pdf objnum in
    match Pdf.lookup_direct pdf "/K" o with
    | Some (Pdf.Array a) -> Pdf.addobj_given_num pdf (objnum, Pdf.add_dict_entry o "/K" (Pdf.Array (lose dangling a)))
    | Some k when dangling k -> Pdf.addobj_given_num pdf (objnum, Pdf.remove_dict_entry o "/K")
    | _ -> ()

(* Erase text from the named property lists [names] in resources [r].
   Returns the new resources, and the names not found there. *)
let strip_named_properties pdf r names =
  if names = [] then (r, []) else
    match Pdf.lookup_direct pdf "/Properties" r with
    | Some (Pdf.Dictionary entries) ->
        let entries =
          map
            (fun (k, v) ->
               if not (mem k names) then (k, v) else
                 match v with
                 | Pdf.Indirect i -> Pdf.addobj_given_num pdf (i, remove_direct (Pdf.lookup_obj pdf i)); (k, v)
                 | v -> (k, remove_direct v))
            entries
        in
          (Pdf.add_dict_entry r "/Properties" (Pdf.Dictionary entries),
           lose (fun n -> List.mem_assoc n entries) names)
    | _ -> (r, names)

(* Forms which, during this redaction run, have had removed content requiring
   processing of what encloses them. Forms are redacted in place, so a form
   drawn more than once will have no markers the second time. Cleared by
   [redact] and [apply]. *)
let forms_needing_outer = null_hash ()

(* Process a content stream's operators. [chain] is the resource chain,
   innermost first. Returns the new operators, whether anything enclosing this
   stream needs processing, and the names of property lists which need erasing
   but which are not this stream's concern. *)
let rec process_stream ~struct_spec pdf ~parent_tree ~visited ~visiting ~chain ~structparents ops =
  let ops = Array.of_list ops in
  let n = Array.length ops in
  (* 1. Find removal points, processing forms recursively. *)
  let names = ref [] in
  let removal =
    Array.map
      (fun op ->
         if was_removed op then true else
           match op with
           | Pdfops.Op_Do name ->
               begin match lookup_resource pdf chain "/XObject" name with
               | Some (d, _) ->
                   begin match Pdf.indirect_number pdf name d with
                   | Some objnum ->
                       let needs_outer, leftover = process_form ~struct_spec pdf ~parent_tree ~visited ~visiting ~chain objnum in
                         names := leftover @ !names;
                         needs_outer
                   | None -> false
                   end
               | None -> false
               end
           | _ -> false)
      ops
  in
  (* 2. Mark the BDC / BMC operators to process. *)
  let needs_outer = ref false in
  let marked = Array.make n false in
  let objrs = ref [] in (* Structure elements of images, and whether removed. *)
  let stack = ref [] in (* Indices of open BDC / BMC, innermost first. *)
  let mark_enclosing () =
    match struct_spec with
    | StructLeave -> ()
    | StructRemoveInnermost ->
        let rec mark = function
          | [] -> needs_outer := true
          | i::t -> marked.(i) <- true; if mcid_of_op pdf chain ops.(i) = None then mark t
        in
          mark !stack
    | _ -> needs_outer := true; iter (fun i -> marked.(i) <- true) !stack
  in
    Array.iteri
      (fun i op ->
         if removal.(i) then
           begin match op with
           | Pdfops.Op_DP (marker, d) ->
               begin match structparent pdf parent_tree d with
               | Some e ->
                   objrs := (e, marker = "/CPDF_REMOVED_IMAGE")::!objrs;
                   (* The image's structure element is the innermost structure item. *)
                   if struct_spec <> StructRemoveInnermost then mark_enclosing ()
               | None -> mark_enclosing ()
               end
           | _ -> mark_enclosing ()
           end;
         match op with
         | Pdfops.Op_BDC _ | Pdfops.Op_BMC _ ->
             stack := i::!stack;
             if struct_spec = StructRemoveAll then marked.(i) <- true
         | Pdfops.Op_EMC ->
             begin match !stack with _::t -> stack := t | [] -> () end
         | _ -> ())
      ops;
  (* 3. Process marked operators and their structure elements. *)
  let ancestors = struct_spec <> StructRemoveInnermost in
    Array.iteri
      (fun i op ->
         if marked.(i) then
           match op with
           | Pdfops.Op_BDC (tag, d) ->
               begin match mcid_of_op pdf chain op with
               | Some mcid when mcid >= 0 && mcid < Array.length structparents ->
                   begin match structparents.(mcid) with
                   | Some objnum -> process_struct_elem pdf ~ancestors visited objnum
                   | None -> ()
                   end
               | _ -> ()
               end;
               begin match d with
               | Pdf.Name n -> names := n::!names
               | d -> ops.(i) <- Pdfops.Op_BDC (tag, remove_direct (Pdf.direct pdf d))
               end
           | _ -> ())
      ops;
    iter
      (fun (e, removed) ->
         if struct_spec <> StructLeave then process_struct_elem pdf ~ancestors visited e;
         if removed then remove_dangling_objrs pdf e)
      !objrs;
    (strip_cpdf_removal_annotations (Array.to_list ops), !needs_outer, !names)

(* Process a Form XObject. Returns whether anything enclosing it needs
   processing, and the names of property lists which need erasing in the
   resources of the stream which draws it. *)
and process_form ~struct_spec pdf ~parent_tree ~visited ~visiting ~chain objnum =
  let cached () = (Hashtbl.mem forms_needing_outer objnum, []) in
  if Hashtbl.mem visiting objnum then cached () else
    match Pdf.lookup_obj pdf objnum with
    | Pdf.Stream ({contents = (dict, _)} as r) as form when Pdf.lookup_direct pdf "/Subtype" dict = Some (Pdf.Name "/Form") ->
        let own_resources =
          match Pdf.lookup_direct pdf "/Resources" dict with
          | Some (Pdf.Dictionary _ as d) -> d
          | _ -> Pdf.Dictionary []
        in
        let chain = own_resources::chain in
        let ops = Pdfops.parse_operators pdf (Pdf.Dictionary (fold_left (fun a r -> match r with Pdf.Dictionary d -> mergedict d a | _ -> a) [] chain)) [form] in
        let interesting =
          struct_spec = StructRemoveAll ||
          List.exists (function op when was_removed op -> true | Pdfops.Op_Do _ -> true | _ -> false) ops
        in
          if not interesting then cached () else
            begin
              Hashtbl.add visiting objnum ();
              let structparents = if struct_spec = StructLeave then [||] else structparents pdf parent_tree dict in
              let ops, needs_outer, names = process_stream ~struct_spec pdf ~parent_tree ~visited ~visiting ~chain ~structparents ops in
              Hashtbl.remove visiting objnum;
              (* A form with /StructParent is itself a structure content item. *)
              let needs_outer =
                if not (needs_outer || struct_spec = StructRemoveAll) || struct_spec = StructLeave then needs_outer else
                  match structparent pdf parent_tree dict with
                  | Some e ->
                      process_struct_elem pdf ~ancestors:(struct_spec <> StructRemoveInnermost) visited e;
                      if struct_spec = StructRemoveInnermost then false else needs_outer
                  | None -> needs_outer
              in
              let own_resources, leftover = strip_named_properties pdf own_resources names in
              (* Write back the form, uncompressed. *)
              let dict = fold_left Pdf.remove_dict_entry (fst !r) ["/Filter"; "/DecodeParms"] in
              let dict =
                if length leftover = length names then dict else
                  match Pdf.find_indirect "/Resources" dict with
                  | Some i -> Pdf.addobj_given_num pdf (i, own_resources); dict
                  | None -> Pdf.add_dict_entry dict "/Resources" own_resources
              in
              let bytes =
                match Pdfops.stream_of_ops ops with
                | Pdf.Stream {contents = (_, Pdf.Got b)} -> b
                | _ -> assert false
              in
                r := (Pdf.add_dict_entry dict "/Length" (Pdf.Integer (Pdfio.bytes_size bytes)), Pdf.Got bytes);
                if needs_outer then Hashtbl.replace forms_needing_outer objnum ();
                (Hashtbl.mem forms_needing_outer objnum, leftover)
            end
    | _ -> cached ()

(* Returns the new operators and the new page resources. *)
let postprocess_structure ~struct_spec pdf page ops =
  let parent_tree = lazy (read_parent_tree pdf) in
  let structparents = if struct_spec = StructLeave then [||] else structparents pdf parent_tree page.Pdfpage.rest in
  let ops, _, names =
    process_stream
      ~struct_spec pdf ~parent_tree ~visited:(null_hash ()) ~visiting:(null_hash ())
      ~chain:[page.Pdfpage.resources] ~structparents ops
  in
    (ops, fst (strip_named_properties pdf page.Pdfpage.resources names))

(* Redact a path on a page *)
let redact_page
  pdf ~text_spec ~image_spec ~inline_image_spec ~vector_spec ~annotation_spec ~struct_spec
  ~path_to_jbig2dec ~path_to_convert ~path_to_jbig2enc ~color ~path:((minx, miny, maxx, maxy) as path) ~invert page
=
  let fi x = if invert then not x else x in
  let f c =
    match c.Cpdfcontent.content with
    | Cpdfcontent.Glyph _ ->
        begin match text_spec with
        | (Remove, Some detection) -> box_matches ~detection ~invert path c.bounding_box
        | _ -> fi false
        end
    | Path _ | Shading _ ->
        begin match vector_spec with
        | (Remove, Some detection) -> box_matches ~detection ~invert path c.bounding_box
        | _ -> fi false
        end
    | InlineImage _ ->
        begin match inline_image_spec with
        | (Remove, Some detection) -> box_matches ~detection ~invert path c.bounding_box
        | _ -> fi false
        end
    | Clip -> false
    | Image (_, false, _) ->
        (* First call. Plain. If false, second call will not run. If true, second call will run to determine whether to chop or remove. *)
        begin match image_spec with
        | ((Remove | Chop), Some detection) -> box_matches ~detection ~invert path c.bounding_box
        | _ -> fi false 
        end
    | Image (_, true, bbr) ->
        (* Second call. Chop determination. If no chop, and first call was true, Cpdfcontent will delete. Otherwise chop. *)
        begin match image_spec with
        | (Chop, Some detection) ->
            (* If box matches, and the overlap is not the whole image, say yes to chop. *)
            if box_matches ~detection ~invert path c.bounding_box then
              begin
                let bminx, bmaxx, bminy, bmaxy =
                  match c.Cpdfcontent.bounding_box with Quad (x0, y0, x1, y1, x2, y2, x3, y3) ->
                    fmin (fmin x0 x1) (fmin x2 x3), fmax (fmax x0 x1) (fmax x2 x3),
                    fmin (fmin y0 y1) (fmin y2 y3), fmax (fmax y0 y1) (fmax y2 y3)
                in
                  let overlap = box_overlap_float minx miny maxx maxy bminx bminy bmaxx bmaxy in
                    bbr := overlap;
                    match overlap with
                    | None -> fi false
                    | Some (ominx, ominy, omaxx, omaxy) ->
                        if (ominx, ominy, omaxx, omaxy) <> (bminx, bminy, bmaxx, bmaxy) then fi true else fi false
              end
            else
              fi false
        | _ -> fi false
        end
  in
  let ops =
    Cpdfcontent.filter
      ~pdf
      ~helpers: {path_to_jbig2dec; path_to_convert; path_to_jbig2enc; color; process_patterns = true}
      ~f
      ~mediabox:(Pdf.parse_rectangle pdf page.Pdfpage.mediabox)
      ~resources:page.Pdfpage.resources
      ~ops:(Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content)
  in
    let ops = Cpdfcontent.postprocess_remove_empty_path_ops ops in
    let ops = Cpdfcontent.postprocess_text_sections ops in
    let ops, resources = postprocess_structure ~struct_spec pdf page ops in
      {page with
         Pdfpage.content = [Pdfops.stream_of_ops ops];
         Pdfpage.resources = resources}

(* Redaction cannot cope with lossy JBIG2, because the round-tripping would
   could introduce new losses, and we don't know the settings that were used
   upon the first compression.  So it's too dangerous. Therefore, we convert
   all JBIG2Lossy to lossless JBIG2 (if possible) or CCITTG4 (if not) before
   embarking upon redaction. This also removes the shared JBIG2Globals, which
   may contain glyph shapes from images we go on to remove. Since recompression
   silently leaves an image as it is if it cannot be decoded, we insist upon
   jbig2dec as well as jbig2enc. *)
let preprocess_jbig2lossy_to_jbig2lossless ~path_to_jbig2dec ~path_to_jbig2enc pdf =
  Pdf.objiter
    (fun objnum s ->
       match s with
       | Pdf.Stream ({contents = dict, _} as reference) ->
         begin match Pdf.lookup_chain pdf dict ["/DecodeParms"; "/JBIG2Globals"] with
         | Some _ ->
             if path_to_jbig2dec = "" then Cpdferror.error "Specify jbig2dec location with -jbig2dec";
             Cpdfimage.recompress_1bpp_jbig2_lossless ~jbig2dec:path_to_jbig2dec ~force:true ~pixel_threshold:0 ~length_threshold:0 ~path_to_jbig2enc pdf s dict reference
         | _ -> ()
         end
       | _ -> ())
     pdf

(* Remove, everywhere in the document, dictionary and array entries which are
   references to the objects in hash set [h]. *)
let remove_references pdf h =
  let remove_dict_entry = lose (function (k, Pdf.Indirect i) -> Hashtbl.mem h i | _ -> false) in
  let remove_array_entry = lose (function (Pdf.Indirect i) -> Hashtbl.mem h i | _ -> false) in
  let rec remove_reference_single_object = function
  | (Pdf.Dictionary d) -> Pdf.recurse_dict remove_reference_single_object (remove_dict_entry d)
  | (Pdf.Stream {contents = (Pdf.Dictionary dict, data)}) ->
      Pdf.Stream {contents = (Pdf.recurse_dict remove_reference_single_object (remove_dict_entry dict), data)}
  | Pdf.Array a -> Pdf.recurse_array remove_reference_single_object (remove_array_entry a)
  | x -> x
  in
    Pdf.objselfmap remove_reference_single_object pdf

(* When widget annotations are removed, the values of their form fields
   remain in the AcroForm. So we remove each field all of whose widgets have
   been removed, together with each ancestor all of whose kids have been
   removed, by removing all references to them. A widget may be merged with
   its field, in which case removing the widget removes the field. If any
   field is removed, we also remove any XFA, since it duplicates the field
   values. *)
let remove_fields_of_widgets pdf widgets =
  if widgets <> [] then
    let removed = hashset_of_list widgets in
    let kids_all_removed objnum =
      match Pdf.lookup_direct pdf "/Kids" (Pdf.Indirect objnum) with
      | Some (Pdf.Array kids) -> List.for_all (function Pdf.Indirect i -> Hashtbl.mem removed i | _ -> false) kids
      | _ -> false
    in
    let rec remove_ancestors objnum =
      match Pdf.indirect_number pdf "/Parent" (Pdf.Indirect objnum) with
      | Some p when not (Hashtbl.mem removed p) && kids_all_removed p ->
          Hashtbl.replace removed p ();
          remove_ancestors p
      | _ -> ()
    in
      iter remove_ancestors widgets;
      remove_references pdf removed;
      ignore (Pdf.remove_chain pdf ["/Root"; "/AcroForm"; "/XFA"])

(* Remove annotations as specified *)
let redact_annotations pdf range ~detection ~invert ~paths =
  Cpdfutil.progress_line "Redacting annotations...";
  let to_delete = ref [] in
  let redact_annotations_page pnum page =
    match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
    | Some (Pdf.Array annots) ->
        let annotation_objnums = option_map (function Pdf.Indirect i -> Some i | _ -> None) annots in
        let page =
          fold_left
            (fun page i ->
              match Pdf.lookup_direct pdf "/Rect" (Pdf.Indirect i) with
              | Some rect ->
                  let minx, miny, maxx, maxy = List.nth paths (pnum - 1) in
                  let aminx, aminy, amaxx, amaxy = Pdf.parse_rectangle pdf rect in
                  if box_matches ~detection ~invert (minx, miny, maxx, maxy) (Quad (aminx, aminy, aminx, amaxy, amaxx, amaxy, amaxx, aminy)) then to_delete =| i;
                  page
              | None ->
                  page)
            page
            annotation_objnums
        in
        let popups_to_delete = ref [] in
        iter
          (fun i ->
            match Pdf.indirect_number pdf "/Parent" (Pdf.Indirect i) with
            | Some i' when mem i' !to_delete -> popups_to_delete =| i
            | _ -> ())
          annotation_objnums;
        {page with
          Pdfpage.rest =
            Pdf.add_dict_entry
              page.Pdfpage.rest
              "/Annots"
              (Pdf.Array (lose (function Pdf.Indirect i -> mem i !to_delete || mem i !popups_to_delete | _ -> false) annots))}
    | _ -> page
  in
  let pdf =
    Cpdfpage.process_pages
      (Pdfpage.ppstub
        (fun pnum page -> if mem pnum range then redact_annotations_page pnum page else page))
      pdf
      range
  in
    remove_fields_of_widgets pdf
      (keep (fun i -> Pdf.lookup_direct pdf "/Subtype" (Pdf.Indirect i) = Some (Pdf.Name "/Widget")) (setify !to_delete));
    pdf

(* Remove any link annotation, anywhere in the document, which points to
   redacted content. Together with the link text, it may hint at redacted
   information. 

   Method: locate all link annotation object numbers by trawl, find those which
   match the path/page by inspecting /A and /Dest, and null out references to
   them in the entire document. *)
let matches_path ~invert ((bminx, bminy, bmaxx, bmaxy) as box) (minx, miny, maxx, maxy) =
  (*Printf.printf "matches_path, box = %f, %f, %f, %f\n" bminx bminy bmaxx bmaxy;
  Printf.printf "matches_path, item = %f, %f, %f, %f\n" minx miny maxx maxy;*)
  box_matches ~detection:Touching ~invert box (Cpdfcontent.Quad (minx, miny, maxx, miny, maxx, maxy, minx, maxy))

let targetpage = function
  | Pdfdest.XYZ (PageObject tp, _, _, _) -> Some tp
  | FitR (PageObject tp, _, _, _, _) -> Some tp
  | Fit (PageObject tp) -> Some tp
  | FitH (PageObject tp, _) -> Some tp
  | FitV (PageObject tp, _) -> Some tp
  | FitB PageObject tp -> Some tp
  | FitBH (PageObject tp, _) -> Some tp
  | FitBV (PageObject tp, _) -> Some tp
  | _ -> None

let matches ~invert ~fastrefnums d link_spec pnum path =
  match targetpage d with
  | None -> false
  | Some targetpage ->
      match Hashtbl.find_opt fastrefnums targetpage with
      | None -> false
      | Some targetpnum ->
          targetpnum = pnum &&
            match link_spec with
            | LinkLeave -> false
            | LinkRemovePage -> true
            | LinkRemoveTouching ->
                (* We build, if possible, a rectangle to represent the target, and check against it. *)
                let rec link_remove_touching = function
                | Pdfdest.XYZ (_, Some l, Some t, _) ->
                    (* Point (l, t). *)
                    matches_path ~invert (l, t, l, t) path
                | XYZ (tp, None, Some t, _) ->
                    (* Null left means any horizontal position: a line at t. *)
                    link_remove_touching (FitH (tp, Some t))
                | XYZ (tp, Some l, None, _) ->
                    (* Null top means any vertical position: a line at l. *)
                    link_remove_touching (FitV (tp, Some l))
                | XYZ (_, None, None, _) ->
                    (* Position unknown, so must match. *)
                    true
                | FitR (_, l, b, r, t) ->
                    (* Normalise, since corners may be given in any order. *)
                    matches_path ~invert (fmin l r, fmin b t, fmax l r, fmax b t) path
                | FitH (tp, Some t) | FitBH (tp, Some t) ->
                    (* Consider a rectangle infinitely wide at position t. *)
                    link_remove_touching (FitR (tp, ~-. max_float, t, max_float, t))
                | FitV (tp, Some l) | FitBV (tp, Some l) ->
                    (* Consider a rectangle infinitely high at position l. *)
                    link_remove_touching (FitR (tp, l, ~-. max_float, l, max_float))
                | FitH (_, None) | FitBH (_, None) | FitV (_, None) | FitBV (_, None) ->
                    (* Position unknown, so must match. *)
                    true
                | Fit _ | FitB _ ->
                    (* Shows whole page, so must match. *)
                    true
                | _ ->
                    (* Unknown *)
                    false
                in
                  link_remove_touching d


let redact_links ~invert ~link_spec pdf pnum path =
  let refnums = Pdf.page_reference_numbers pdf in
  let fastrefnums = hashtable_of_dictionary (combine refnums (indx refnums)) in
  let to_remove = ref [] in
    Pdf.objiter
      (fun objnum obj ->
         match Pdf.lookup_direct pdf "/Subtype" obj with
         | Some (Pdf.Name "/Link") -> 
             begin match Pdf.lookup_direct pdf "/A" obj with
             | Some a ->
                 begin match Pdf.lookup_direct pdf "/S" a, Pdf.lookup_direct pdf "/D" a with
                 | Some (Pdf.Name "/GoTo"), Some d ->
                     if matches ~invert ~fastrefnums (Pdfdest.read_destination ~shallow:false pdf d) link_spec pnum path then to_remove =| objnum
                 | _ -> ()
                 end
             | None ->
                 begin match Pdf.lookup_direct pdf "/Dest" obj with
                 | Some d ->
                     if matches ~invert ~fastrefnums (Pdfdest.read_destination ~shallow:false pdf d) link_spec pnum path then to_remove =| objnum
                 | None -> () 
                 end
             end
         | _ -> ())
      pdf;
    remove_references pdf (hashset_of_list !to_remove);
    pdf

(* Remove any bookmark pointing to redacted content - its title may contain
   some or all of the redacted information. *)
let redact_bookmarks ~invert ~bookmark_spec pdf pnum path =
  let marks = Pdfmarks.read_bookmarks ~preserve_actions:true pdf in
  let marks_deep = Pdfmarks.read_bookmarks ~preserve_actions:false pdf in
  let refnums = Pdf.page_reference_numbers pdf in
  let fastrefnums = hashtable_of_dictionary (combine refnums (indx refnums)) in
  let marks' =
    map2
      (fun mark {Pdfmarks.target} ->
        if matches ~invert ~fastrefnums target bookmark_spec pnum path then
          (* Blank it out. Can't remove since might make the tree malformed. *)
          {mark with Pdfmarks.text = ""; target = NullDestination} 
        else
          mark)
      marks
      marks_deep
  in
    Pdfmarks.add_bookmarks marks' pdf

let redact
  pdf ~text_spec ~image_spec ~inline_image_spec ~vector_spec ~annotation_spec ~bookmark_spec ~link_spec ~struct_spec
  ~path_to_jbig2dec ~path_to_convert ~path_to_jbig2enc ~paths ~invert ~show ~color ~outline ~opacity ~linewidth ~underneath range
=
  (* Normalise, since rectangles may be given with negative width or height. *)
  let paths = map (fun (x0, y0, x1, y1) -> (fmin x0 x1, fmin y0 y1, fmax x0 x1, fmax y0 y1)) paths in
  Hashtbl.clear forms_needing_outer;
  (* Lossy JBIG2 must be made lossless before chopping, and its shared globals
     removed before removing images. Redacting text alone needs neither. *)
  if fst image_spec <> Leave then preprocess_jbig2lossy_to_jbig2lossless ~path_to_jbig2dec ~path_to_jbig2enc pdf;
  Cpdfutil.progress_line "Redacting content...";
  let pdf =
    Cpdfpage.process_pages
      (Pdfpage.ppstub
        (fun pnum page ->
           if mem pnum range then
             let path = List.nth paths (pnum - 1) in
               redact_page
                 pdf ~text_spec ~image_spec ~inline_image_spec ~vector_spec ~annotation_spec ~struct_spec
                 ~path_to_jbig2dec ~path_to_convert ~path_to_jbig2enc ~color ~path ~invert page else page))
      pdf
      range
  in
    let pdf = ref pdf in
      iter
        (fun pnum ->
          let path = List.nth paths (pnum - 1) in
            if bookmark_spec <> LinkLeave then pdf := redact_bookmarks ~invert ~bookmark_spec !pdf pnum path;
            if link_spec <> LinkLeave then pdf := redact_links ~invert ~link_spec !pdf pnum path)
        range;
      let pdf = !pdf in
      let pdf =
        match annotation_spec with
        | Remove, Some detection -> redact_annotations pdf range ~detection ~invert ~paths
        | _ -> pdf
      in
      if show then
        begin
          Cpdfutil.progress_line "Adding redaction appearance...";
          if length (collate compare (sort compare paths)) = 1 then
            let minx, miny, maxx, maxy = hd paths in
              Cpdfaddtext.addrectangle
                false (Printf.sprintf "%s %s" (string_of_float (maxx -. minx)) (string_of_float (maxy -. miny)))
                color outline linewidth opacity (Cpdfposition.PosLeft(minx, miny)) "/Absolute" underneath range pdf
          else
            let pdf = ref pdf in
              iter
                (fun pnum ->
                  let minx, miny, maxx, maxy = List.nth paths (pnum - 1) in
                    pdf :=
                      Cpdfaddtext.addrectangle
                        false (Printf.sprintf "%s %s" (string_of_float (maxx -. minx)) (string_of_float (maxy -. miny)))
                        color outline linewidth opacity (Cpdfposition.PosLeft(minx, miny)) "/Absolute" underneath [pnum] !pdf)
                range;
              !pdf
        end
      else
        pdf

let redact_add_rectangle_pnum pdf ~path:(minx, miny, maxx, maxy) ~color ~outline ~opacity ~linewidth ~underneath pnum =
  Cpdfaddtext.addrectangle
    false (Printf.sprintf "%s %s" (string_of_float (maxx -. minx)) (string_of_float (maxy -. miny)))
    color outline linewidth opacity (Cpdfposition.PosLeft(minx, miny)) "/Absolute" underneath [pnum] pdf


(* Apply redaction annotations. *)
let apply
  pdf ~appearance ~text_spec ~image_spec ~inline_image_spec ~vector_spec ~annotation_spec ~bookmark_spec ~link_spec ~struct_spec ~path_to_jbig2dec
  ~path_to_convert ~path_to_jbig2enc ?(typ="/Redact") ~invert ~show ~color ~outline ~opacity ~linewidth ~underneath range
=
  let show = if appearance then false else show in
  Hashtbl.clear forms_needing_outer;
  (* Lossy JBIG2 must be made lossless before chopping, and its shared globals
     removed before removing images. Redacting text alone needs neither. *)
  if fst image_spec <> Leave then preprocess_jbig2lossy_to_jbig2lossless ~path_to_jbig2dec ~path_to_jbig2enc pdf;
  let rectangles = ref [] in
  let apply_page pnum page =
    match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
    | Some (Pdf.Array annots) ->
        let redact_annotation_objnums =
          option_map
            (function Pdf.Indirect i when Pdf.lookup_direct pdf "/Subtype" (Pdf.Indirect i) = Some (Pdf.Name typ) -> Some i | _ -> None)
            annots
        in
        let popups_of_redactions =
          option_map
            (function Pdf.Indirect i when Pdf.lookup_direct pdf "/Subtype" (Pdf.Indirect i) = Some (Pdf.Name "/Popup") ->
               let parent =
                 match Pdf.indirect_number pdf "/Parent" (Pdf.Indirect i) with
                 | Some i -> i
                 | _ -> 0
               in
                 if mem parent redact_annotation_objnums then Some i else None
             | _ -> None)
            annots
        in
        let page =
          fold_left
            (fun page i ->
              match Pdf.lookup_direct pdf "/QuadPoints" (Pdf.Indirect i) with
              | Some (Pdf.Array quadpoints) when quadpoints <> [] ->
                  let paths =
                    option_map
                      (function
                       | [x1; y1; x2; y2; x3; y3; x4; y4] ->
                           let minx = fmin (fmin x1 x2) (fmin x3 x4) in
                           let maxx = fmax (fmax x1 x2) (fmax x3 x4) in
                           let miny = fmin (fmin y1 y2) (fmin y3 y4) in
                           let maxy = fmax (fmax y1 y2) (fmax y3 y4) in
                             Some (minx, miny, maxx, maxy)
                       | _ -> None)
                      (splitinto 8 (map (Pdf.getnum pdf) quadpoints))
                  in
                    rectangles := map (fun path -> (pnum, path)) paths @ !rectangles;
                    let page =
                      fold_left
                       (fun page path ->
                          redact_page
                            pdf ~text_spec ~image_spec ~inline_image_spec ~vector_spec ~annotation_spec ~struct_spec
                            ~path_to_jbig2dec ~path_to_convert ~path_to_jbig2enc ~color ~path ~invert page)
                       page
                       paths
                    in
                      if appearance then
                        begin match Pdf.lookup_immediate "/RO" (Pdf.direct pdf (Pdf.Indirect i)) with
                        | Some (Pdf.Indirect ro) -> Cpdfannot.stamp_annotation_appearance pdf page (Pdf.Indirect i) ro
                        | _ -> page
                        end
                      else
                        page
              | _ ->
                  match Pdf.lookup_direct pdf "/Rect" (Pdf.Indirect i) with
                  | Some rect ->
                      let path = Pdf.parse_rectangle pdf rect in
                        rectangles =| (pnum, path);
                      let page =
                        redact_page
                          pdf ~text_spec ~image_spec ~inline_image_spec ~vector_spec ~annotation_spec ~struct_spec
                          ~path_to_jbig2dec ~path_to_convert ~path_to_jbig2enc ~color ~path ~invert page
                      in
                        if appearance then
                          begin match Pdf.lookup_immediate "/RO" (Pdf.direct pdf (Pdf.Indirect i)) with
                          | Some (Pdf.Indirect ro) -> Cpdfannot.stamp_annotation_appearance pdf page (Pdf.Indirect i) ro
                          | _ -> page
                          end
                        else
                          page
                  | None ->
                      page)
            page
            redact_annotation_objnums
        in
        {page with
          Pdfpage.rest =
            Pdf.add_dict_entry
              page.Pdfpage.rest
              "/Annots"
              (Pdf.Array (lose (function Pdf.Indirect i -> mem i redact_annotation_objnums || mem i popups_of_redactions | _ -> false) annots))}
    | _ -> page
  in
    let pdf =
      Cpdfpage.process_pages
        (Pdfpage.ppstub
          (fun pnum page -> if mem pnum range then apply_page pnum page else page))
        pdf
        range
    in
      fold_left
        (fun pdf (pnum, path) ->
           let pdf = if bookmark_spec = LinkLeave then pdf else redact_bookmarks ~invert ~bookmark_spec pdf pnum path in
           let pdf = if link_spec = LinkLeave then pdf else redact_links ~invert ~link_spec pdf pnum path in
           let pdf = 
             match annotation_spec with
             | (Remove, Some detection) -> redact_annotations pdf [pnum] ~detection ~invert ~paths:(many path (Pdfpage.endpage pdf))
             | _ -> pdf
           in
             if show then redact_add_rectangle_pnum pdf ~path ~color ~outline ~opacity ~linewidth ~underneath pnum else pdf)
        pdf
        !rectangles

let colour ~light = function
  | Cpdfcontent.Glyph _ -> [Pdfops.Op_G (if light then 1. else 0.)] (* Black *)
  | Cpdfcontent.InlineImage _ -> [if light then Pdfops.Op_RG {Pdfops.red = 1.; green = 0.5; blue = 0.5} else Pdfops.Op_RG {Pdfops.red = 1.; green = 0.; blue = 0.}] (* Red *)
  | Cpdfcontent.Image _ -> [if light then Pdfops.Op_RG {Pdfops.red = 0.5; green = 1.; blue = 0.5} else Pdfops.Op_RG {Pdfops.red = 0.; green = 1.; blue = 0.}] (* Green *)
  | Cpdfcontent.Path _ -> [if light then Pdfops.Op_RG {Pdfops.red = 0.5; green = 0.5; blue = 1.} else Pdfops.Op_RG {Pdfops.red = 0.; green = 0.; blue = 1.}] (* Blue *)
  | Cpdfcontent.Shading _ -> [if light then Pdfops.Op_RG {Pdfops.red = 0.5; green = 1.; blue = 1.} else Pdfops.Op_RG {Pdfops.red = 0.; green = 1.; blue = 1.}] (* Cyan *)
  | Cpdfcontent.Clip -> [Pdfops.Op_d ([4.; 4.], 0.); Pdfops.Op_G (if light then 1. else 0.)] (* Black, dashed. *)

let mkbox ~light {Cpdfcontent.content; bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} =
  [Pdfops.Op_q] @
  colour ~light content @ [Pdfops.Op_w 0.5] @
  [Pdfops.Op_m {Pdfops.x = x0; y = y0}; Op_l {Pdfops.x = x1; y = y1}; Op_l {Pdfops.x = x2; y = y2}; Op_l {Pdfops.x = x3; y = y3}; Op_h; Op_S] @
  [Pdfops.Op_Q]

let mkannotbox ~light (minx, miny, maxx, maxy) =
  [if light then Pdfops.Op_RG {Pdfops.red = 1.0; green = 1.0; blue = 0.5} else Pdfops.Op_RG {Pdfops.red = 1.0; green = 1.0; blue = 0.}] @ [Pdfops.Op_w 1.0] @
  [Pdfops.Op_m {Pdfops.x = minx; y = miny}; Op_l {Pdfops.x = minx; y = maxy}; Op_l {Pdfops.x = maxx; y = maxy}; Op_l {Pdfops.x = maxx; y = miny}; Op_l {Pdfops.x = minx; y = miny}; Op_h; Op_S]

let show_annotation_bounding_boxes ~fast ~light pdf range =
  Cpdfutil.progress_line "Finding annotations...";
  let show_annotation_bounding_boxes_page pdf page =
    map
      (fun annot -> annot.Pdfannot.rectangle)
      (Pdfannot.annotations_of_page pdf page)
  in
  let bboxes = ref [] in
  let pdf =
    Cpdfpage.process_pages
      (Pdfpage.ppstub
        (fun pnum page -> if mem pnum range then (bboxes =| (pnum, show_annotation_bounding_boxes_page pdf page); page) else page))
           pdf
           range
  in
    let pdf = ref pdf in
    Cpdfutil.progress_line "Showing annotations...";
    let content_of_boxes boxes = flatten (map (mkannotbox ~light) boxes) in
    let opss =
      map
        (fun n -> match lookup n !bboxes with | Some boxes -> content_of_boxes boxes | None -> [])
        (ilist 1 (Pdfpage.endpage !pdf))
    in
      Cpdftweak.append_page_content_multiple_ops opss false fast !pdf

let select_boxes shape boxes =
  match shape with 
  | None -> boxes
  | Some (minx, miny, maxx, maxy) ->
      keep (fun box -> box_matches ~detection:Touching ~invert:false (minx, miny, maxx, maxy) box.Cpdfcontent.bounding_box) boxes

let show_bounding_boxes ~fast ~paths ~light pdf range =
  let pdf = show_annotation_bounding_boxes ~fast ~light pdf range in
  Cpdfutil.progress_line "Finding page content bounding boxes...";
  let show_bounding_boxes_page page =
    let ops = Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content in
    let page_boxes = ref [] in
      ignore
        (Cpdfcontent.filter
           ~pdf
           ~helpers:Cpdfcontent.empty_helpers
           ~f:(fun page_obj -> page_boxes =| page_obj; false)
           ~mediabox:(Pdf.parse_rectangle pdf page.Pdfpage.mediabox)
           ~resources:page.Pdfpage.resources
           ~ops);
      !page_boxes
  in
  let bboxes = ref [] in
  let pdf =
    Cpdfpage.process_pages
      (Pdfpage.ppstub
        (fun pnum page -> if mem pnum range then (bboxes =| (pnum, show_bounding_boxes_page page); page) else page))
           pdf
           range
  in
    let pdf = ref pdf in
    Cpdfutil.progress_line "Showing page content bounding boxes...";
    let content_of_boxes pnum boxes =
      let path = List.nth paths (pnum - 1) in
        flatten (map (mkbox ~light) (select_boxes path boxes))
    in
    let opss =
      map
        (fun pnum -> match lookup pnum !bboxes with Some boxes -> content_of_boxes pnum boxes | None -> [])
        (ilist 1 (Pdfpage.endpage !pdf))
    in
      Cpdftweak.append_page_content_multiple_ops opss false fast !pdf

let redact_whole_page ~struct_spec ~link_spec ~bookmark_spec pdf range =
  (* Widget annotations on the redacted pages, whose form fields must go too. *)
  let widgets = ref [] in
  let pdf =
    Cpdfpage.process_pages
      (Pdfpage.ppstub
         (fun pnum page ->
            if mem pnum range then
              begin
                begin match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
                | Some (Pdf.Array annots) ->
                    iter
                      (function
                       | Pdf.Indirect i when Pdf.lookup_direct pdf "/Subtype" (Pdf.Indirect i) = Some (Pdf.Name "/Widget") -> widgets =| i
                       | _ -> ())
                      annots
                | _ -> ()
                end;
                {page with
                   Pdfpage.content = [];
                   Pdfpage.resources = Pdf.Dictionary [];
                   Pdfpage.rest = Pdf.remove_dict_entry (Pdf.remove_dict_entry page.Pdfpage.rest "/Annots") "/Thumb"}
              end
            else
              page))
      pdf
      range
  in
    remove_fields_of_widgets pdf (setify !widgets);
    if struct_spec <> StructLeave then
      begin
        Cpdfutil.progress_line "Trimming structure tree...";
        Pdfst.trim_structure_tree pdf (Cpdfpagespec.invert_range (Pdfpage.endpage pdf) range)
      end;
    if link_spec <> LinkLeave || bookmark_spec <> LinkLeave then
      begin
      Cpdfutil.progress_line "Trimming links and/or bookmarks...";
      let pdf = ref pdf in
        iter
          (fun pnum ->
             Cpdfutil.progress_page pnum;
             let path = (~-. max_float, ~-. max_float, max_float, max_float) in
             let pdf' = if bookmark_spec <> LinkLeave then redact_bookmarks ~invert:false ~bookmark_spec !pdf pnum path else !pdf in
             let pdf'' = if link_spec <> LinkLeave then redact_links ~invert:false ~link_spec pdf' pnum path else pdf' in
               Cpdfutil.progress_endpage ();
               pdf := pdf'')
          range;
        Cpdfutil.progress_done ();
        !pdf
      end
    else
      pdf
