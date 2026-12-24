(* Superimpose text, page numbers etc. *)
open Pdfutil
open Cpdfutil
open Cpdferror

(** Rotation *)
type rotation = Rot0 | Rot90 | Rot180 | Rot270

(* Process UTF8 text to charcodes, given the charcode extractor of a font. If
[two_byte], as for a composite font, each charcode is written as two bytes. *)
let charcodes_of_utf8 ?(quiet=false) ?(two_byte=false) extractor s =
  let codepoints = Pdftext.codepoints_of_utf8 s in
    let charcodes =
      option_map
        (fun codepoint ->
           match extractor codepoint with
           | Some cc -> Some cc
           | None ->
               if not quiet then Pdfe.log (Printf.sprintf "Warning: character not found in font for unicode codepoint 0x%X\n" codepoint);
               None)
        codepoints
    in
    if two_byte
      then implode (flatten (map (fun c -> [char_of_int ((c lsr 8) land 0xff); char_of_int (c land 0xff)]) charcodes))
      else implode (map char_of_int charcodes)

(* Get the width of some text in the given font *)
let width_of_text font text =
  match font with
  | Pdftext.SimpleFont {Pdftext.fontmetrics = Some fontmetrics} ->
       begin try
         fsum (map (fun c -> fontmetrics.(int_of_char c)) (explode text))
       with
         _ -> 0.
       end
  | _ -> 0.

(* Find a font already in a page's resources, by its name there or base font. *)
let find_named_font pdf page fontname =
  match Pdf.lookup_direct pdf "/Font" page.Pdfpage.resources with
  | Some (Pdf.Dictionary d as fontdict) ->
      begin match Pdf.lookup_direct pdf fontname fontdict with
      | Some font -> Some font
      | None ->
          List.find_map
            (fun (_, v) -> if Pdf.lookup_direct pdf "/BaseFont" v = Some (Pdf.Name fontname) then Some v else None)
            d
      end
  | _ -> None

let text_width_of_named_font pdf page fontname s =
  match find_named_font pdf page fontname with
  | None -> error (Printf.sprintf "font %s not found" fontname)
  | Some fontobj ->
      let font = Pdftext.read_font pdf fontobj in
      let charcodes = charcodes_of_utf8 (Pdftext.charcode_extractor_of_font_real font) s in
        match font with
        | Pdftext.StandardFont (sf, encoding) -> float (Pdfstandard14.textwidth false encoding sf charcodes)
        | Pdftext.SimpleFont {fontmetrics = Some _} -> width_of_text font charcodes
        | _ -> error (Printf.sprintf "cannot find the width of text in font %s" fontname)

(* With [raw], text in a standard or existing font is already charcodes. (In an
embedded font, we choose the charcodes, so the text is always UTF8.) *)
let ops
  ~raw rotation font fontpack fontpackpdfobjs fontname longest_w x y rotate hoffset voffset outline linewidth
  unique_fontname unique_fontnames unique_extgstatename colour fontsize text textwidth position
  rot rot_h_offset rot_v_offset font_extractor
=
  let textops =
    match fontpack with
    | Some fontpack ->
        let codepoints = Pdftext.codepoints_of_utf8 text in
        let triples = option_map (Cpdfembed.get_char fontpack) codepoints in
          flatten
            (map
              (fun (fontnum, op) -> [Pdfops.Op_Tf (List.nth unique_fontnames fontnum, fontsize); op])
              (Cpdfembed.show_runs triples))
    | None ->
        match font with
        | Some f -> [Pdfops.Op_Tf (unique_fontname, fontsize); Cpdfembed.show_text f (if raw then text else charcodes_of_utf8 (Lazy.force font_extractor) text)]
        | None -> [Pdfops.Op_Tf (unique_fontname, fontsize); Pdfops.Op_Tj text]
  in
    [Pdfops.begin_artifact;
     Pdfops.Op_q;
     Pdfops.Op_BMC "/CPDFSTAMP";
      Pdfops.Op_cm
        (Pdftransform.matrix_of_transform
          [Pdftransform.Translate (x -. hoffset +. rot_h_offset, y -. voffset +. rot_v_offset);
           Pdftransform.Rotate ((0., 0.), rotate +. rot)]);
      Pdfops.Op_BT]
    @ (if outline then [Pdfops.Op_w linewidth; Pdfops.Op_Tr 1] else [Pdfops.Op_Tr 0])
    @ [colour_op colour; colour_op_stroke colour]
    @ (match unique_extgstatename with None -> [] | Some n -> [Pdfops.Op_gs n])
    @ textops
    @ [Pdfops.Op_ET; Pdfops.Op_EMC; Pdfops.Op_Q; Pdfops.end_artifact]

(* Find the h-offset for justification based on the longest width, the current
width, the justification and the position. *)
let find_justification_offsets rotation longest_w w position j =
  let open Cpdfposition in
  match rotation with
  | Rot90 | Rot270 ->
    let j =
      match j with
      | CentreJustify -> CentreJustify
      | LeftJustify -> if rotation = Rot270 then RightJustify else LeftJustify
      | RightJustify -> if rotation = Rot270 then LeftJustify else RightJustify
    in
      begin match j with
      | LeftJustify ->
          begin match position with
          | TopLeft _ | TopRight _ | Top _ -> 0.
          | Left _ | PosLeft _ | PosCentre _ | Centre | PosRight _ | Right _ -> (longest_w -. w) /. 2.
          | BottomLeft _ | Bottom _ | BottomRight _ -> longest_w -. w
          | Diagonal -> 0.
          | ReverseDiagonal -> 0.
          end
      | RightJustify ->
          begin match position with
          | TopLeft _ | TopRight _ | Top _ -> ~-.(longest_w -. w)
          | Left _ | PosLeft _ | PosCentre _ | Centre | PosRight _ | Right _ -> ~-.((longest_w -. w) /. 2.)
          | BottomLeft _ | Bottom _ | BottomRight _ -> 0.
          | Diagonal -> 0.
          | ReverseDiagonal -> 0.
          end
      | CentreJustify ->
          begin match position with
          | TopLeft _ | TopRight _ | Top _ -> ~-.((longest_w -. w) /. 2.)
          | Left _ | PosLeft _ | PosCentre _ | Centre | PosRight _ | Right _ -> 0.
          | BottomLeft _ | Bottom _ | BottomRight _ -> (longest_w -. w) /. 2.
          | Diagonal -> 0.
          | ReverseDiagonal -> 0.
          end
      end
  | Rot0 | Rot180 ->
    let j =
      match j with
      | CentreJustify -> CentreJustify
      | LeftJustify -> if rotation = Rot180 then RightJustify else LeftJustify
      | RightJustify -> if rotation = Rot180 then LeftJustify else RightJustify
    in
      begin match j with
      | LeftJustify ->
          begin match position with
          | TopLeft _ | Left _ | PosLeft _ | BottomLeft _ -> 0.
          | Top _ | PosCentre _ | Bottom _ | Centre -> (longest_w -. w) /. 2.
          | TopRight _ | BottomRight _ | PosRight _ | Right _ -> longest_w -. w
          | Diagonal -> 0.
          | ReverseDiagonal -> 0.
          end
      | RightJustify ->
          begin match position with
          | TopLeft _ | Left _ | PosLeft _ | BottomLeft _ -> ~-.(longest_w -. w)
          | Top _ | PosCentre _ | Bottom _ | Centre -> ~-.((longest_w -. w) /. 2.)
          | TopRight _ | BottomRight _ | PosRight _ | Right _ -> 0.
          | Diagonal -> 0.
          | ReverseDiagonal -> 0.
          end
      | CentreJustify ->
          begin match position with
          | TopLeft _ | Left _ | PosLeft _ | BottomLeft _ -> ~-.((longest_w -. w) /. 2.)
          | Top _ | PosCentre _ | Bottom _ | Centre -> 0.
          | TopRight _ | BottomRight _ | PosRight _ | Right _ -> (longest_w -. w) /. 2.
          | Diagonal -> 0.
          | ReverseDiagonal -> 0.
          end
      end

(* Lex an integer from the table *)
let extract_num header s =
  match Pdfgenlex.lex_string (Hashtbl.find header s) with
    [Pdfgenlex.LexInt i] -> Pdf.Integer i
  | [Pdfgenlex.LexReal f] -> Pdf.Real f
  | _ -> raise (Failure ("extract_num: " ^ s))

(* For finding the height for URL links, we try to find the Cap Height for the
   font. We fall back to using the font size alone if we cannot get the cap
   height. *)
let cap_height font fontname =
  match font with
  | Some (Pdftext.SimpleFont {fontdescriptor = Some {capheight}}) ->
      Some capheight
  | _ ->
      try
        let font = unopt (Pdftext.standard_font_of_name ("/" ^ fontname)) in
        let header, _, _, _ = Pdfstandard14.afm_data font in
          let capheight = try extract_num header "CapHeight" with _ -> Pdf.Integer 0 in
            Some (match capheight with Pdf.Integer i -> float_of_int i | Pdf.Real r -> r | _ -> 0.)
      with
        _ -> None
        
(* Expand specials and date codes in a single pass, so that text substituted
   in (e.g. a filename or bookmark title) is never itself expanded. *)
let process_text time text m =
  Cpdfstrftime.strftime ~time ~specials:m text

(* Find any %URL, sub in the text and return the new text together with a list
   of ordered (line num, URL, startpos, endpos) data.
   This will be used after any other %Specials have been processed, so that the
   positions do not change. *)

(* text|url]abc -> text, url, abc *)
let extract_url line =
  let text, rest = cleavewhile (neq '|') line in
    if rest = [] then error "bad %URL syntax in text" else
    let url, rest = cleavewhile (neq ']') (tl rest) in
      if rest = [] then error "bad %URL syntax in text" else
      (text, url, tl rest)

(* multiple %URL[a|b] *)
let get_urls_line line =
  let line = explode line in
  let urls = ref [] in
  let pos = ref 0 in
  let outline = ref [] in
  let rec loop = function
    | '%'::'U'::'R'::'L'::'['::t ->
        let text, url, rest = extract_url t in
          outline := rev text @ !outline;
          urls := (implode url, !pos, !pos + length text)::!urls;
          pos += length text;
          loop rest
    | h::t ->
        outline := h::!outline;
        pos += 1;
        loop t
    | [] -> ()
  in
    loop line;
    (implode (rev !outline), rev !urls)

(* Return page label at pdf page num, or page number in arabic if no label *) 
let pagelabel pdf num =
  Pdfpagelabels.pagelabeltext_of_pagenumber
    num
    (Pdfpagelabels.complete (Pdfpagelabels.read pdf))

(*let debug pdf fastrefnums =
  iter
    (fun m -> Printf.printf "%i %s (%i)\n" m.Pdfmarks.level (Pdftext.utf8_of_pdfdocstring m.Pdfmarks.text) (Pdfpage.pagenumber_of_target ~fastrefnums pdf m.Pdfmarks.target))*)
    
(* Return UTF8 of current bookmark at given level at start of page. No bookmark
   available = empty string. 

   Method: Remove from the list anything from end up to the last mark which is
   at higher level. This prevents sections in an earlier chapter showing up as
   bookmarks in a later chapter if no section has yet been introduced in that
   chapter.  Do this by reversing, then keeping everything up to any higher
   level. Then re-reverse and filter to only the level required.  Then, We want
   the first which is on the target page or, if none, the last available. *)
(* Bookmarks and a fast page-reference lookup, computed only if a %Bookmark
   special is actually used, and then only once per document. *)
let bookmark_info pdf =
  lazy
    (let refnums = Pdf.page_reference_numbers pdf in
     let fastrefnums = hashtable_of_dictionary (combine refnums (indx refnums)) in
       (Pdfmarks.read_bookmarks ~preserve_actions:false pdf, fastrefnums))

let bookmark info level pdf num =
  let marks, fastrefnums = Lazy.force info in
  let before = takewhile (fun mark -> Pdfpage.pagenumber_of_target ~fastrefnums pdf mark.Pdfmarks.target <= num) marks in
  let pickfrom = keep (fun mark -> mark.Pdfmarks.level = level) (rev (fst (cleavewhile (fun mark -> mark.Pdfmarks.level >= level) (rev before)))) in
  let on_target_page, before_target_page = List.partition (fun mark -> Pdfpage.pagenumber_of_target ~fastrefnums pdf mark.Pdfmarks.target = num) pickfrom in
    match on_target_page with
    | h::_ -> Pdftext.utf8_of_pdfdocstring h.Pdfmarks.text
    | [] ->
        match before_target_page with
        | _::_ -> Pdftext.utf8_of_pdfdocstring (last before_target_page).Pdfmarks.text
        | [] -> ""

let replace_pairs info pdf endpage filename bates batespad num page =
    [
     "%PageDiv2", (fun () -> string_of_int ((num + 1) / 2));
     "%Page", (fun () -> string_of_int num);
     "%Roman", (fun () -> roman_upper num);
     "%roman", (fun () -> roman_lower num);
     "%filename", (fun () -> filename);
     "%Label", (fun () -> pagelabel pdf num);
     "%EndPage", (fun () -> string_of_int endpage);
     "%EndLabel", (fun () -> pagelabel pdf endpage);
     "%Bookmark0", (fun () -> bookmark info 0 pdf num);
     "%Bookmark1", (fun () -> bookmark info 1 pdf num);
     "%Bookmark2", (fun () -> bookmark info 2 pdf num);
     "%Bookmark3", (fun () -> bookmark info 3 pdf num);
     "%Bookmark4", (fun () -> bookmark info 4 pdf num);
     "%Bates",
        (fun () ->
          (let numstring = string_of_int (bates + num - 1) in
           match batespad with
             None -> numstring
           | Some w ->
               if String.length numstring >= w
                 then numstring
                 else implode (many '0' (w - String.length numstring)) ^ numstring))]

let expand_lines info text time pdf endpage filename bates batespad num page lines =
  let expanded_lines =
    map
      (function text ->
         process_text time text (replace_pairs info pdf endpage filename bates batespad num page))
      lines
  in
    (* process URLs for justification too *)
    map (fun line -> fst (get_urls_line line)) expanded_lines

let addtext
  time lines linewidth outline fast colour fontname encoding bates batespad
  fontsize fontpack font fontpdfobj fontpackpdfobjs underneath position hoffset voffset text pages 
  relative_to_box opacity justification filename shift raw url_border rotation
  extractor font_extractor width_fonts pdf
=
  let endpage = Pdfpage.endpage pdf in
  let info = bookmark_info pdf in
  let shifts = Cpdfcoord.parse_coordinates pdf shift in
  let addtext_page num page =
    let shift_x, shift_y = List.nth shifts (num - 1) in
    let resources', unique_extgstatename =
      if opacity < 1.0 then
        let dict =
          match Pdf.lookup_direct pdf "/ExtGState" page.Pdfpage.resources with
          | Some d -> d
          | None -> Pdf.Dictionary []
        in
          (* Each line of text is added separately, so an entry made for an
          earlier line, or any identical one, is used if there is one. *)
          let existing =
            match dict with
            | Pdf.Dictionary d ->
                List.find_map
                  (function
                   | (k, Pdf.Dictionary ([("/ca", Pdf.Real a); ("/CA", Pdf.Real b)] | [("/CA", Pdf.Real b); ("/ca", Pdf.Real a)]))
                       when a = opacity && b = opacity -> Some k
                   | _ -> None)
                  d
            | _ -> None
          in
          match existing with
          | Some k -> page.Pdfpage.resources, Some k
          | None ->
          let unique_extgstatename = Pdf.unique_key "gs" dict in
            let dict' =
              Pdf.add_dict_entry dict unique_extgstatename
                (Pdf.Dictionary [("/ca", Pdf.Real opacity); ("/CA", Pdf.Real opacity)])
            in
              Pdf.add_dict_entry page.Pdfpage.resources "/ExtGState" dict', Some unique_extgstatename
      else
        page.Pdfpage.resources, None
    in
      let fontdict =
        match Pdf.lookup_direct pdf "/Font" page.Pdfpage.resources with
        | None -> Pdf.Dictionary []
        | Some d -> d
      in
        (* A font read to find widths, cached by object number, since it is
        read for every line, on every page. *)
        let read_width_font font =
          match font with
          | Pdf.Indirect i ->
              begin match Hashtbl.find_opt width_fonts i with
              | Some f -> f
              | None -> let f = Pdftext.read_font pdf font in Hashtbl.add width_fonts i f; f
              end
          | _ -> Pdftext.read_font pdf font
        in
        let calc_textwidth text =
          match fontpack with
          | Some fontpack ->
              let widthss =
                map2 (fun n font -> Cpdftype.font_widths (fontname ^ string_of_int n) font fontsize) (indx (fst fontpack)) (fst fontpack)
              in
              let triples = option_map (Cpdfembed.get_char fontpack) (Pdftext.codepoints_of_utf8 text) in
              let widths = map (fun (charcode, fontnum, _) -> (List.nth widthss fontnum).(charcode)) triples in
                fsum widths +. fontsize *. float (Cpdfembed.total_kern triples) /. 1000.
          | None ->
          match font with
          | Some (Pdftext.StandardFont (f, encoding)) ->
              (* Measure just what [ops] will show: the same charcodes, kerned. *)
              let charcodes = if raw then text else charcodes_of_utf8 ~quiet:true (Lazy.force font_extractor) text in
              let rawwidth = Pdfstandard14.textwidth !Cpdfembed.do_kern encoding f charcodes in
                (float rawwidth *. fontsize) /. 1000.
          | Some font ->
              let rawwidth = width_of_text font text in
                (rawwidth *. fontsize) /. 1000.
          | None -> 
              let font =
                match Pdf.lookup_direct pdf "/Font" page.Pdfpage.resources with
                | Some fontdict ->
                    begin match Pdf.lookup_direct pdf fontname fontdict with
                    | Some font ->
                        (* The reference, if it is one, so the font can be cached. *)
                        begin match Pdf.lookup_immediate fontname fontdict with
                        | Some (Pdf.Indirect _ as r) -> r
                        | _ -> font
                        end
                    | None ->
                       (* For each item in the fontdict, follow its value and find the basename. If it matches, return that font *)
                       let font = ref None in
                       iter
                         (fun (k, v) ->
                            match Pdf.lookup_direct pdf "/BaseFont" v with
                            | Some (Pdf.Name n) when n = fontname -> font := Some v
                            | _ -> ())
                         (match fontdict with Pdf.Dictionary d -> d | _ -> []);
                       match !font with Some f -> f | None -> failwith (Printf.sprintf "addtext: font %s not found" fontname)
                    end
                | _ -> failwith "addtext: font not found for width"
              in
                let rawwidth = width_of_text (read_width_font font) text in
                  (rawwidth *. fontsize) /. 1000.
        in
        (* Each line of text is added separately, so the font may already be in
        the page's resources, from an earlier line. If so, its name there is
        used, rather than adding it again under another. *)
        let existing_name fd obj =
          match obj, fd with
          | Pdf.Indirect i, Pdf.Dictionary d ->
              List.find_map (function (k, Pdf.Indirect j) when j = i -> Some k | _ -> None) d
          | _ -> None
        in
        let unique_fontname =
          match existing_name fontdict fontpdfobj with
          | Some k -> k
          | None -> Pdf.unique_key "F" fontdict
        in
        let fd = ref fontdict in
        let unique_fontnames =
          match fontpack with None -> [] | Some _ ->
            map
              (fun i ->
                match existing_name fontdict (Pdf.Indirect i) with
                | Some k -> k
                | None ->
                    let key = Pdf.unique_key "F" !fd in
                      fd := Pdf.add_dict_entry !fd key Pdf.Null;
                      key)
              fontpackpdfobjs
        in
          let ops, urls, x, y, hoffset, voffset, text, joffset, rot, rot_h_offset, rot_v_offset, rotate =
            let text = process_text time text (replace_pairs info pdf endpage filename bates batespad num page) in
            let text, urls = get_urls_line text in
            let expanded_lines = expand_lines info text time pdf endpage filename bates batespad num page lines in
            (* For a font we add, calc_textwidth and ops find the charcodes. For
            an existing font, we do so here, once the specials are expanded, and
            move the URL positions to match. *)
            let text, urls, expanded_lines =
              if raw || font <> None then text, urls, expanded_lines else
                let extractor, two_byte = Lazy.force extractor in
                let convert ~quiet = charcodes_of_utf8 ~quiet ~two_byte extractor in
                let convert_pos p = String.length (convert ~quiet:true (String.sub text 0 p)) in
                  convert ~quiet:false text,
                  map (fun (url, s, e) -> (url, convert_pos s, convert_pos e)) urls,
                  map (convert ~quiet:true) expanded_lines
            in
            let textwidth = calc_textwidth text
            and allwidths = map calc_textwidth expanded_lines in
              let longest_w = last (sort compare allwidths) in
              let joffset = find_justification_offsets rotation longest_w textwidth position justification in
              let (xmin, ymin, xmax, ymax) as mediabox =
                if relative_to_box = "/Absolute" then
                  (0., 0., 0., 0.)
                else if relative_to_box <> "/MediaBox" then
                  match Pdf.lookup_direct pdf relative_to_box page.Pdfpage.rest with
                  | Some pdfobject -> Pdf.parse_rectangle pdf (Pdf.direct pdf pdfobject)
                  | None -> Pdf.parse_rectangle pdf page.Pdfpage.mediabox
                else
                  Pdf.parse_rectangle pdf page.Pdfpage.mediabox
              in
                let x, y, rotate = Cpdfposition.calculate_position false textwidth mediabox position in
                  let rotate2 = if rotation = Rot180 then rotate +. rad_of_deg 180. else rotate in
                  let hoffset, voffset =
                    if position = Diagonal
                      then
                        begin if rotation = Rot180 then
                          let angle = atan ((ymax -. ymin) /. (xmax -. xmin)) in
                          let dx = cos angle *. textwidth in
                          let dy = sin angle *. textwidth in
                            (-. (cos ((pi /. 2.) -. rotate2) *. voffset)) -. dx, sin ((pi /. 2.) -. rotate2) *. voffset -. dy
                        else
                          -. (cos ((pi /. 2.) -. rotate2) *. voffset), sin ((pi /. 2.) -. rotate2) *. voffset
                        end
                    else if position = ReverseDiagonal
                      then
                        begin if rotation = Rot180 then
                          let angle = atan ((ymax -. ymin) /. (xmax -. xmin)) in
                          let dx = cos angle *. textwidth in
                          let dy = sin angle *. textwidth in
                            (-. (cos ((pi /. 2.) -. rotate2) *. voffset)) -. dx, sin ((pi /. 2.) -. rotate2) *. voffset +. dy
                        else
                          -. (cos ((pi /. 2.) -. rotate2) *. voffset), sin ((pi /. 2.) -. rotate2) *. voffset
                        end
                    else hoffset, voffset 
                  in
            let rot =
              match rotation with
              | Rot0 -> 0. | Rot90 -> rad_of_deg 270. | Rot180 -> rad_of_deg 180. | Rot270 -> rad_of_deg 90.
            in
            let rot_h_offset, rot_v_offset =
              match position with
              | Cpdfposition.TopLeft _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> 0., 0.
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> 0., ~-.textwidth
                  end
              | Cpdfposition.Top _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> textwidth /. 2., 0.
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> textwidth /. 2., ~-.textwidth
                  end
              | Cpdfposition.TopRight _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> textwidth, 0.
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> textwidth, ~-.textwidth
                  end
              | Cpdfposition.Right _ | Cpdfposition.PosRight _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> textwidth, textwidth /. 2.
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> textwidth, ~-.textwidth /. 2.
                  end
              | Cpdfposition.BottomRight _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> textwidth, textwidth
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> textwidth, 0.
                  end
              | Cpdfposition.Bottom _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> textwidth /. 2., textwidth
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> textwidth /. 2., 0.
                  end
              | Cpdfposition.BottomLeft _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> 0., textwidth
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> 0., 0.
                  end
              | Cpdfposition.Left _  | Cpdfposition.PosLeft _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> 0., textwidth /. 2.
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> 0., ~-.textwidth /. 2.
                  end
              | Cpdfposition.Centre | Cpdfposition.PosCentre _ ->
                  begin match rotation with
                  | Rot0 -> 0., 0.
                  | Rot90 -> textwidth /. 2., textwidth /. 2.
                  | Rot180 -> textwidth, 0.
                  | Rot270 -> textwidth /. 2., ~-.(textwidth /. 2.)
                  end
              | Cpdfposition.Diagonal -> 0., 0.
              | Cpdfposition.ReverseDiagonal -> 0., 0.
            in
              let hoffset, voffset =
                match rotation with
                | Rot90 | Rot270 -> hoffset, voffset -. joffset
                | _ -> hoffset +. joffset, voffset
              in
                match font with
                | Some f ->
                    ops ~raw rotation font fontpack fontpackpdfobjs fontname longest_w (x +. shift_x) (y +. shift_y) rotate hoffset voffset outline linewidth
                    unique_fontname unique_fontnames unique_extgstatename colour fontsize text textwidth position rot rot_h_offset rot_v_offset font_extractor,
                    urls, x, y, hoffset, voffset, text, joffset, rot, rot_h_offset, rot_v_offset, rotate
                | None ->
                    ops ~raw rotation font fontpack fontpackpdfobjs fontname longest_w (x +. shift_x) (y +. shift_y) rotate hoffset voffset outline linewidth
                    fontname unique_fontnames None colour fontsize text textwidth position rot rot_h_offset rot_v_offset font_extractor,
                    urls, x, y, hoffset, voffset, text, joffset, rot, rot_h_offset, rot_v_offset, rotate
          in
            let newresources =
              match fontpack with
              | Some fontpack ->
                  let newfontdict =
                    let fd = ref fontdict in
                      iter2
                        (fun i n ->
                          fd := Pdf.add_dict_entry !fd (List.nth unique_fontnames n) (Pdf.Indirect i))
                        fontpackpdfobjs
                        (indx0 fontpackpdfobjs);
                      !fd
                  in
                    Pdf.add_dict_entry resources' "/Font" newfontdict
              | None ->
                  match font with
                  | Some f ->
                      let newfontdict =
                        Pdf.add_dict_entry fontdict unique_fontname fontpdfobj
                      in
                        Pdf.add_dict_entry resources' "/Font" newfontdict
                  | None -> page.Pdfpage.resources
          in
            (* Build annotations from URL data (get_urls and some sense of metrics) *)
            let annot (x0, y0, x1, y1, x2, y2, x3, y3) (minx, miny, maxx, maxy) url =
              Pdf.Dictionary
                [("/Subtype", Pdf.Name "/Link");
                 ("/QuadPoints", Pdf.Array [Pdf.Real x0; Pdf.Real y0; Pdf.Real x3; Pdf.Real y3; Pdf.Real x1; Pdf.Real y1; Pdf.Real x2; Pdf.Real y2]);
                 ("/Rect", Pdf.Array [Pdf.Real minx; Pdf.Real miny; Pdf.Real maxx; Pdf.Real maxy]);
                 ("/BS", Pdf.Dictionary [("/W", Pdf.Integer (if url_border then 1 else 0))]);
                 ("/A", Pdf.Dictionary [("/URI", Pdf.String url);
                                        ("/Type", Pdf.Name "/Action");
                                        ("/S", Pdf.Name "/URI")])]
            in
            let annots =
              let annot_coord text pos =
                let before = take (explode text) pos in
                  calc_textwidth (implode before)
              in
                map
                  (fun (url, s, e) ->
                     let sx = annot_coord text s in
                     let ex = annot_coord text e in
                     let x2, y2 = x -. hoffset -. joffset, y -. voffset in
                     let height =
                       match cap_height font fontname with
                       | Some c -> (c *. fontsize) /. 1000.
                       | None -> fontsize
                     in
                       let minx, miny, maxx, maxy = (x2 +. sx, y2, x2 +. ex, y2 +. height) in
                       let (x0, y0, x1, y1, x2, y2, x3, y3), final_rectangle =
                         let transform =
                           Pdftransform.matrix_of_transform
                             [Pdftransform.Translate (rot_h_offset, rot_v_offset);
                              Pdftransform.Rotate ((x2, y2), rot +. rotate)]
                         in
                         let (x0, y0) = Pdftransform.transform_matrix transform (minx, miny) in
                         let (x1, y1) = Pdftransform.transform_matrix transform (maxx, maxy) in
                         let (x2, y2) = Pdftransform.transform_matrix transform (minx, maxy) in
                         let (x3, y3) = Pdftransform.transform_matrix transform (maxx, miny) in
                           let minx = fmin (fmin x0 x1) (fmin x2 x3) in
                           let miny = fmin (fmin y0 y1) (fmin y2 y3) in
                           let maxx = fmax (fmax x0 x1) (fmax x2 x3) in
                           let maxy = fmax (fmax y0 y1) (fmax y2 y3) in
                             (x0, y0, x1, y1, x2, y2, x3, y3), (minx, miny, maxx, maxy)
                       in
                         Pdf.Indirect (Pdf.addobj pdf (annot (x0, y0, x1, y1, x2, y2, x3, y3) final_rectangle url)))
                urls
            in
            let newrest =
              if annots = [] then page.Pdfpage.rest else
                let existing =
                  match Pdf.lookup_direct pdf "/Annots" page.Pdfpage.rest with
                  | Some (Pdf.Array a) -> a
                  | _ -> []
                in
                  Pdf.add_dict_entry page.Pdfpage.rest "/Annots" (Pdf.Array (annots @ existing))
            in
            let page =
              {page with
                 Pdfpage.resources = newresources;
                 Pdfpage.rest = newrest}
            in
              if underneath
                then Pdfpage.prepend_operators pdf ops ~fast:fast page
                else Pdfpage.postpend_operators pdf ops ~fast:fast page
  in
    Cpdfpage.process_pages (Pdfpage.ppstub addtext_page) pdf pages

(* Prev is a list of lists of characters *)
let split_at_newline t =
  let rec split_at_newline_inner prev = function
    | [] -> rev (map implode (map rev prev))
    | '\\'::'\\'::'n'::t -> split_at_newline_inner (('n'::'\\'::'\\'::hd prev)::tl prev) t
    | '\\'::'n'::t -> split_at_newline_inner ([]::prev) t
    | h::t -> split_at_newline_inner ((h::hd prev)::tl prev) t
  in
    split_at_newline_inner [[]] (explode t)

let rec unescape_chars prev = function
  | [] -> rev prev
  | '\\'::('0'..'7' as a)::('0'..'7' as b)::('0'..'7' as c)::t ->
       let chr = char_of_int (int_of_string ("0o" ^ implode [a;b;c])) in
         unescape_chars (chr::prev) t
  | '\\'::'\\'::t -> unescape_chars ('\\'::prev) t
  | '\\'::c::t when c <> 'n' -> unescape_chars (c::prev) t
  | h::t -> unescape_chars (h::prev) t

let unescape_string s =
  implode (unescape_chars [] (explode s))

let
  addtexts linewidth outline fast fontname cpdffont bates batespad
  colour position linespacing fontsize underneath text pages relative_to_box opacity
  justification midline topline rotation filename shift ?(raw=false) url_border pdf
=
  if pages = [] then pdf else
  let time = Cpdfstrftime.current_time () in
  let endpage = Pdfpage.endpage pdf in
  let ps = Pdfpage.pages_of_pagetree pdf in
  let used = null_hash () in
  let lines = map unescape_string (split_at_newline text) in
  let info = bookmark_info pdf in
  (* Raw text need not be valid UTF8. *)
  let raw_charcodes = raw && (match cpdffont with Cpdfembed.EmbedInfo _ -> false | _ -> true) in
  iter2
    (fun num page ->
       let expanded_lines = expand_lines info text time pdf endpage filename bates batespad num page lines in
         let codepoints = map (if raw_charcodes then (fun s -> map int_of_char (explode s)) else Pdftext.codepoints_of_utf8) expanded_lines in
         iter (iter (fun x -> Hashtbl.replace used x ())) codepoints)
    pages
    (map (fun x -> List.nth ps (x - 1)) pages);
  if Hashtbl.length used = 0 then pdf else (* Avoid trying to build truetype font with no used set. *)
  let realfontname = ref fontname in
  let font, fontpack =
    match cpdffont with
    | Cpdfembed.PreMadeFontPack f ->
        Some (hd (fst f)), None
    | Cpdfembed.EmbedInfo {fontfile; fontname; encoding} ->
        let embedded = Cpdfembed.embed_truetype pdf ~fontfile ~fontname ~codepoints:(map fst (list_of_hashtbl used)) ~encoding in
          Some (hd (fst embedded)), Some embedded 
    | Cpdfembed.ExistingNamedFont -> None, None
  in
  let fontpdfobj =
    match font with
    | Some (Pdftext.StandardFont _ as font) ->
        Pdf.Indirect (Pdftext.write_font pdf font)
    | Some f ->
        Pdf.Indirect (Pdftext.write_font pdf f)
    | None -> 
        let firstpage =
          List.nth (Pdfpage.pages_of_pagetree pdf) (hd pages - 1)
        in
        match Pdf.lookup_direct pdf "/Font" firstpage.Pdfpage.resources with
        | Some fontdict ->
            begin match Pdf.lookup_direct pdf fontname fontdict with
            | Some font -> font
            | _ ->
               (* For each item in the fontdict, follow its value and find the basename. If it matches, return that font *)
               let font = ref None in
               iter
                 (fun (k, v) ->
                    match Pdf.lookup_direct pdf "/BaseFont" v with
                    | Some (Pdf.Name n) when n = fontname ->
                        font := Some v; realfontname := k
                    | _ -> ())
                 (match fontdict with Pdf.Dictionary d -> d | _ -> []);
               match !font with Some f -> f | None -> failwith (Printf.sprintf "addtext: font %s not found" fontname)
            end
        | _ -> failwith "addtext: font dictionary not present"
  in
    (* The font is read once, not for every line on every page: reading it
    parses any /ToUnicode CMap. *)
    let extractor =
      lazy
        (let font = Pdftext.read_font pdf fontpdfobj in
         let two_byte = match font with Pdftext.CIDKeyedFont _ -> true | _ -> false in
           Pdftext.charcode_extractor_of_font_real ~debug:false font, two_byte)
    in
    let font_extractor =
      lazy (match font with
            | Some f -> Pdftext.charcode_extractor_of_font_real ~debug:false f
            | None -> (fun _ -> None))
    in
    let width_fonts = Hashtbl.create 16 in
    let lines = map unescape_string (split_at_newline text) in
    let lines = match rotation with Rot180 | Rot270 -> rev lines | _ -> lines in
      let pdf = ref pdf in
        let voffset =
          let open Cpdfposition in
          match position with
          | Bottom _ | BottomLeft _ | BottomRight _ ->
              ref (0. -. (linespacing *. fontsize *. (float (length lines) -. 1.)))
          | Left _ | Right _ ->
              (* Vertically align *)
              ref (0. -. (linespacing *. ((fontsize *. (float (length lines) -. 1.)) /. 2.)))
          | Diagonal | ReverseDiagonal ->
              (* Change so that the whole paragraph sits on the centre... *)
              ref (0. -. ((linespacing *. fontsize *. (float (length lines) -. 1.)) /. 2.))
          | _ -> ref 0.
        in
        let hoffset =
          ref 0.
        in
          if midline then
            begin match font with
              | Some (Pdftext.StandardFont (font, _)) ->
                  let baseline_adjustment =
                    (fontsize *. float (Pdfstandard14.baseline_adjustment font)) /. 1000.
                  in
                    begin match rotation with
                    | Rot0 -> voffset := !voffset +. baseline_adjustment
                    | Rot90 -> hoffset := !hoffset +. baseline_adjustment
                    | Rot180 -> voffset := !voffset -. baseline_adjustment
                    | Rot270 -> hoffset := !hoffset -. baseline_adjustment
                    end
              | Some (Pdftext.SimpleFont {fontdescriptor = Some {capheight}})  ->
                    begin match rotation with
                    | Rot0 -> voffset := !voffset +. fontsize *. capheight /. 2. /. 1000.
                    | Rot90 -> hoffset := !hoffset +. fontsize *. capheight /. 2. /. 1000.
                    | Rot180 -> voffset := !voffset -. fontsize *. capheight /. 2. /. 1000.
                    | Rot270 -> hoffset := !hoffset -. fontsize *. capheight /. 2. /. 1000.
                    end
              | _ ->
                  Pdfe.log "Unable to find midline adjustment in this font\n"
            end
          else
          if topline then
            begin match font with
              | Some (Pdftext.StandardFont (font, _)) ->
                  let baseline_adjustment =
                    (fontsize *. float (Pdfstandard14.baseline_adjustment font) *. 2.0) /. 1000.
                  in
                    begin match position with
                    | Diagonal | ReverseDiagonal ->
                        voffset := !voffset +. baseline_adjustment
                    | _ ->
                        begin match rotation with
                        | Rot0 -> voffset := !voffset +. baseline_adjustment
                        | Rot90 -> hoffset := !hoffset +. baseline_adjustment
                        | Rot180 -> voffset := !voffset -. baseline_adjustment
                        | Rot270 -> hoffset := !hoffset -. baseline_adjustment
                        end
                    end
              | Some (Pdftext.SimpleFont {fontdescriptor = Some {capheight}})  ->
                    begin match position with
                    | Diagonal | ReverseDiagonal ->
                        voffset := !voffset +. fontsize *. capheight /. 1000.                        
                    | _ ->
                        begin match rotation with
                        | Rot0 -> voffset := !voffset +. fontsize *. capheight /. 1000.
                        | Rot90 -> hoffset := !hoffset +. fontsize *. capheight /. 1000.
                        | Rot180 -> voffset := !voffset -. fontsize *. capheight /. 1000.
                        | Rot270 -> hoffset := !hoffset -. fontsize *. capheight /. 1000.
                        end
                    end
              | _ ->
                  Pdfe.log "Unable to find topline adjustment in this font\n"
            end;
          let encoding =
            match font with
            | Some (Pdftext.StandardFont (_, e)) -> e
            | Some (Pdftext.SimpleFont {encoding}) -> encoding
            | _ -> Pdftext.WinAnsiEncoding
          in
            let fontpackpdfobjs =
              match cpdffont with
              | Cpdfembed.EmbedInfo {fontfile; fontname; encoding} ->
                  let codepoints = map fst (list_of_hashtbl used) in
                  let fonts = fst (Cpdfembed.embed_truetype !pdf ~fontfile ~fontname ~codepoints ~encoding) in
                    map (Pdftext.write_font !pdf) fonts
              | _ -> []
            in
              iter
                (fun line ->
                   let voff, hoff = !voffset, !hoffset in
                     pdf :=
                       addtext time lines linewidth outline fast colour !realfontname encoding
                       bates batespad fontsize fontpack font fontpdfobj fontpackpdfobjs underneath
                       position hoff voff line pages relative_to_box opacity justification filename
                       shift raw url_border rotation extractor font_extractor width_fonts !pdf;
                     begin match rotation with
                     | Rot90 | Rot270 -> hoffset := !hoffset +. (linespacing *. fontsize)
                     | _ -> voffset := !voffset +. (linespacing *. fontsize)
                     end)
                lines;
                !pdf

let addrectangle
  fast coord colour outline linewidth opacity position relative_to_box
  underneath range pdf
=
  let addrectangle_page _ page =
    let resources', unique_extgstatename =
      if opacity < 1.0 then
        let dict =
          match Pdf.lookup_direct pdf "/ExtGState" page.Pdfpage.resources with
          | Some d -> d
          | None -> Pdf.Dictionary []
        in
          let unique_extgstatename = Pdf.unique_key "gs" dict in
            let dict' =
              Pdf.add_dict_entry dict unique_extgstatename
                (Pdf.Dictionary [("/ca", Pdf.Real opacity); ("/CA", Pdf.Real opacity)])
            in
              Pdf.add_dict_entry page.Pdfpage.resources "/ExtGState" dict', Some unique_extgstatename
      else
        page.Pdfpage.resources, None
    in
    let mediabox =
      if relative_to_box = "/Absolute" then (0., 0., 100., 100.) else
      if relative_to_box <> "/MediaBox" then
        match Pdf.lookup_direct pdf relative_to_box page.Pdfpage.rest with
        | Some pdfobject -> Pdf.parse_rectangle pdf (Pdf.direct pdf pdfobject)
        | None -> Pdf.parse_rectangle pdf page.Pdfpage.mediabox
      else
        Pdf.parse_rectangle pdf page.Pdfpage.mediabox
    in
    let w, h =
      match Cpdfcoord.parse_units_string pdf page coord with
      | [w; h] -> w, h
      | _ -> error ("bad coordinate specification " ^ coord)
    in
    let x, y, _ =
      Cpdfposition.calculate_position false w mediabox position
    in
    let x, y =
      match position with
        Cpdfposition.Top _ | Cpdfposition.TopLeft _ | Cpdfposition.TopRight _ -> (x, y -. h)
      | Cpdfposition.Centre | Cpdfposition.PosCentre _ -> (x, y -. (h /. 2.))
      | _ -> (x, y)
    in
    let ops =
      Pdfops.begin_artifact::
      [
       Pdfops.Op_q;
       Pdfops.Op_BMC "/CPDFSTAMP";
       colour_op colour;
       colour_op_stroke colour;
      ]
      @
     (if outline then [Pdfops.Op_w linewidth] else [])
     @
     (match unique_extgstatename with None -> [] | Some n -> [Pdfops.Op_gs n])
     @
     [
       Pdfops.Op_re {Pdfops.rx = x; ry = y; rw = w; rh = h};
       (if outline then Pdfops.Op_s else Pdfops.Op_f);
       Pdfops.Op_EMC;
       Pdfops.Op_Q
      ]
     @ [Pdfops.end_artifact]
    in
      let page = {page with Pdfpage.resources = resources'} in
        if underneath
          then Pdfpage.prepend_operators pdf ops ~fast:fast page
          else Pdfpage.postpend_operators pdf ops ~fast:fast page
  in
    Cpdfpage.process_pages (Pdfpage.ppstub addrectangle_page) pdf range
