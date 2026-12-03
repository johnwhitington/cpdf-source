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

(* Cpdfcontent has annotated where objects have been removed. We use this to
   remove marked content sections (but not their contents) if they contain
   removed objects. Either the innermost, or all. Remove Cpdf's annotations too. *)
let was_removed = function Pdfops.Op_MP ("/CPDF_REMOVED_PATH" | "/CPDF_REMOVED_TEXT" | "/CPDF_CHOPPED_IMAGE" | "/CPDF_REMOVED_IMAGE") -> true | _ -> false

let strip_cpdf_removal_annotations = lose was_removed

let remove_direct = function
  | Pdf.Dictionary _ as d ->
      Pdf.remove_dict_entry (Pdf.remove_dict_entry (Pdf.remove_dict_entry d "/Alt") "/ActualText") "/T"
  | x -> x

let structparents pdf page =
  let parent_tree =
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/StructTreeRoot"; "/ParentTree"] with
    | Some x -> Pdftree.read_number_tree pdf x
    | None -> []
  in
    match Pdf.lookup_direct pdf "/StructParents" page.Pdfpage.rest with
    | Some (Pdf.Integer i) ->
        begin match lookup (string_of_int i) parent_tree with
        | Some (Pdf.Indirect i) ->
            begin match Pdf.direct pdf (Pdf.Indirect i) with
            | Pdf.Array a -> Array.of_list (option_map (function Pdf.Indirect i -> Some i | _ -> None) a)
            | _ -> [||]
            end
        | Some (Pdf.Array a) -> Array.of_list (option_map (function Pdf.Indirect i -> Some i | _ -> None) a)
        | Some x -> [||]
        | None -> [||]
        end
    | _ -> [||]

let process_op pdf structparents = function
  | Pdfops.Op_BDC (n, d) ->
      begin match Pdf.lookup_direct pdf "/MCID" d with
      | Some (Pdf.Integer mcid) ->
          (*Printf.printf "Looking for MCID %i\n" mcid;*)
          begin try
            let n = Array.get structparents mcid in
            let o = Pdf.lookup_obj pdf n in
              (*Printf.printf "mcid points to %s\n" (Pdfwrite.string_of_pdf o);*)
              (*Printf.printf "Indirect %i: %s\n" n (Pdfwrite.string_of_pdf o);
              Printf.printf "Indirect --> %i: %s\n" n (Pdfwrite.string_of_pdf (remove_direct o));*)
              Pdf.addobj_given_num pdf (n, remove_direct o)
          with
            Invalid_argument _ -> ()
          end
      | _ -> ()
      end;
      (*Printf.printf "%s: %s\n" n (Pdfwrite.string_of_pdf d);
      Printf.printf "--> %s: %s\n" n (Pdfwrite.string_of_pdf (remove_direct d));*)
      Pdfops.Op_BDC (n, remove_direct d)
  | op -> op

(* Only consider MCID ones. *)
let is_candidate_bdc pdf = function
   | Pdfops.Op_BDC (n, d) ->
       begin match Pdf.lookup_direct pdf "/MCID" d with
       | Some (Pdf.Integer mcid) -> true
       | _ -> false
       end
   | op -> false

let rec postprocess_structure_ops pdf ~struct_spec structparents removal level a = function
  | [] ->
      (*Printf.printf "Op is %s, level is %i\n" "ENDSTREAM" level;*)
      rev a
  | op::t ->
      (*Printf.printf "Op is %s, level is %i\n" (Pdfops.string_of_op op) level;*)
      let op =
         match struct_spec with
         | StructRemoveAll -> process_op pdf structparents op
         | _ -> op
      in
        if was_removed op then
          begin match struct_spec with
          | StructRemoveInnermost ->
              (* Go back up and process the innermost BDC which contains an MCID. *)
              let finished = ref false in
              let checklevel = ref level in
              iter
                (function
                 | Pdfops.Op_EMC -> checklevel += 1
                 | (Pdfops.Op_BDC _ | Pdfops.Op_BMC _) as op ->
                     begin match op with
                     | Pdfops.Op_BDC (_, d) ->
                         (*Printf.printf
                            "For %s, level = %i, !checklevel = %i, so process is %b\n"
                            (Pdfwrite.string_of_pdf d) level !checklevel (!checklevel <= level && is_candidate_bdc pdf op && not !finished);*)
                         if !checklevel <= level && is_candidate_bdc pdf op && not !finished then
                           begin
                             ignore (process_op pdf structparents op);
                             set finished
                           end;
                     | _ -> ()
                     end;
                     checklevel -= 1
                 | _ -> ())
                a
          | StructRemoveContaining ->
              (* Go back up and process any BDC which contains this MP. *)
              let checklevel = ref level in
              let highest = ref max_int in
                iter
                  (function
                    | Pdfops.Op_EMC -> checklevel += 1
                    | (Pdfops.Op_BDC _ | Pdfops.Op_BMC _) as op ->
                        begin match op with
                        | Pdfops.Op_BDC (_, d) ->
                            (*Printf.printf
                              "For %s, level = %i, !checklevel = %i, highest = %i so process is %b\n"
                              (Pdfwrite.string_of_pdf d) level !checklevel !highest (!checklevel <= level && !checklevel < !highest);*)
                            if !checklevel <= level && !checklevel < !highest then
                              begin
                                ignore (process_op pdf structparents op);
                                highest := max !checklevel level
                              end
                        | _ -> ()
                        end;
                        checklevel -= 1
                    | _ -> ())
                  a
          | _ -> ()
          end;
      let change = match op with | Pdfops.Op_BDC _ | Pdfops.Op_BMC _ -> 1 | Pdfops.Op_EMC -> -1 | _ -> 0 in
        postprocess_structure_ops pdf ~struct_spec structparents removal (level + change) (op::a) t

let postprocess_structure ~struct_spec pdf page ops =
  match struct_spec with
  | StructLeave -> strip_cpdf_removal_annotations ops
  | removal ->
      let structparents = structparents pdf page in
      let ops = postprocess_structure_ops pdf ~struct_spec structparents removal 0 [] ops in
        strip_cpdf_removal_annotations ops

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
      ~helpers: {path_to_jbig2dec; path_to_convert; path_to_jbig2enc; color}
      ~f
      ~mediabox:(Pdf.parse_rectangle pdf page.Pdfpage.mediabox)
      ~resources:page.Pdfpage.resources
      ~ops:(Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content)
  in
    let ops = Cpdfcontent.postprocess_remove_empty_path_ops ops in
    let ops = Cpdfcontent.postprocess_text_sections ops in
    let ops = postprocess_structure ~struct_spec pdf page ops in
      {page with
         Pdfpage.content = [Pdfops.stream_of_ops ops]}

(* Redaction cannot cope with lossy JBIG2, because the round-tripping would
   could introduce new losses, and we don't know the settings that were used
   upon the first compression.  So it's too dangerous. Therefore, we convert
   all JBIG2Lossy to lossless JBIG2 (if possible) or CCITTG4 (if not) before
   embarking upon redaction. *)
let preprocess_jbig2lossy_to_jbig2lossless ?jbig2dec ~path_to_jbig2enc pdf =
  Pdf.objiter
    (fun objnum s ->
       match s with
       | Pdf.Stream ({contents = dict, _} as reference) ->
         begin match Pdf.lookup_chain pdf dict ["/DecodeParms"; "/JBIG2Globals"] with
         | Some _ ->
             Cpdfimage.recompress_1bpp_jbig2_lossless ?jbig2dec ~force:true ~pixel_threshold:0 ~length_threshold:0 ~path_to_jbig2enc pdf s dict reference
         | _ -> ()
         end
       | _ -> ())
     pdf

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
    Cpdfpage.process_pages
      (Pdfpage.ppstub
        (fun pnum page -> if mem pnum range then redact_annotations_page pnum page else page))
      pdf
      range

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
    let h = hashset_of_list !to_remove in
    let remove_dict_entry = lose (function (k, Pdf.Indirect i) -> Hashtbl.mem h i | _ -> false) in
    let remove_array_entry = lose (function (Pdf.Indirect i) -> Hashtbl.mem h i | _ -> false) in
    let rec remove_reference_single_object = function
    | (Pdf.Dictionary d) -> Pdf.recurse_dict remove_reference_single_object (remove_dict_entry d)
    | (Pdf.Stream {contents = (Pdf.Dictionary dict, data)}) ->
        Pdf.Stream {contents = (Pdf.recurse_dict remove_reference_single_object (remove_dict_entry dict), data)}
    | Pdf.Array a -> Pdf.recurse_array remove_reference_single_object (remove_array_entry a)
    | x -> x
    in
      Pdf.objselfmap remove_reference_single_object pdf;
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
  preprocess_jbig2lossy_to_jbig2lossless ~jbig2dec:path_to_jbig2dec ~path_to_jbig2enc pdf;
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
  preprocess_jbig2lossy_to_jbig2lossless ~jbig2dec:path_to_jbig2dec ~path_to_jbig2enc pdf;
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
  | Cpdfcontent.InlineImage _ -> [if light then Pdfops.Op_RG (1., 0.5, 0.5) else Pdfops.Op_RG (1., 0., 0.)] (* Red *)
  | Cpdfcontent.Image _ -> [if light then Pdfops.Op_RG (0.5, 1., 0.5) else Pdfops.Op_RG (0., 1., 0.)] (* Green *)
  | Cpdfcontent.Path _ -> [if light then Pdfops.Op_RG (0.5, 0.5, 1.) else Pdfops.Op_RG (0., 0., 1.)] (* Blue *)
  | Cpdfcontent.Shading _ -> [if light then Pdfops.Op_RG (0.5, 1., 1.) else Pdfops.Op_RG (0., 1., 1.)] (* Cyan *)
  | Cpdfcontent.Clip -> [Pdfops.Op_d ([4.; 4.], 0.); Pdfops.Op_G (if light then 1. else 0.)] (* Black, dashed. *)

let mkbox ~light {Cpdfcontent.content; bounding_box = Quad (x0, y0, x1, y1, x2, y2, x3, y3)} =
  [Pdfops.Op_q] @
  colour ~light content @ [Pdfops.Op_w 0.5] @
  [Pdfops.Op_m (x0, y0); Op_l (x1, y1); Op_l (x2, y2); Op_l (x3, y3); Op_h; Op_S] @
  [Pdfops.Op_Q]

let mkannotbox ~light (minx, miny, maxx, maxy) =
  [if light then Pdfops.Op_RG (1.0, 1.0, 0.5) else Pdfops.Op_RG (1.0, 1.0, 0.)] @ [Pdfops.Op_w 1.0] @
  [Pdfops.Op_m (minx, miny); Op_l (minx, maxy); Op_l (maxx, maxy); Op_l (maxx, miny); Op_l (minx, miny); Op_h; Op_S]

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
  let pdf =
    Cpdfpage.process_pages
      (Pdfpage.ppstub
         (fun pnum page ->
            if mem pnum range then
              {page with
                 Pdfpage.content = [];
                 Pdfpage.resources = Pdf.Dictionary [];
                 Pdfpage.rest = Pdf.remove_dict_entry (Pdf.remove_dict_entry page.Pdfpage.rest "/Annots") "/Thumb"}
            else
              page))
      pdf
      range
  in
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
