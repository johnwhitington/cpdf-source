open Pdfutil
open Cpdferror

(* Escape a file name for Ghostscript's -sOutputFile, which treats % as the
start of a format specifier. *)
let gs_escape_filename s =
  String.concat "%%" (String.split_on_char '%' s)

(* Ghostscript -sPageList for an ascending list of pages, e.g "1-3,5". *)
let gs_pagelist pages =
  let rec runs = function
    | [] -> []
    | p::t ->
        let rec extend last = function
          | q::t when q = last + 1 -> extend q t
          | t -> last, t
        in
          let last, rest = extend p t in
            (if last = p then string_of_int p else string_of_int p ^ "-" ^ string_of_int last) :: runs rest
  in
    String.concat "," (runs pages)

(* Run Ghostscript with the given arguments, returning true if it succeeded. *)
let run_gs path_to_ghostscript args =
  begin match Sys.getenv_opt "CPDF_SHOW_EXT" with
  | Some "true" -> flprint (Filename.quote_command path_to_ghostscript args ^ "\n")
  | _ -> ()
  end;
  match
    Unix.waitpid [] (Unix.create_process path_to_ghostscript (Array.of_list (path_to_ghostscript::args)) Unix.stdin Unix.stdout Unix.stderr)
  with
  | (_, Unix.WEXITED 0) -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

(* Render the pages [pnums] with Ghostscript, returning a table from page
number to the name of the file holding that page's image. [gs_args output
pagelist] gives the arguments for rendering the pages in [pagelist] to the
file name or pattern [output]. The pages are split into contiguous chunks, and
each chunk is rendered by one Ghostscript process, several running at once.
If a process fails, or does not make exactly one file per page, its pages are
rendered again one call per page, as if there were no chunks. If that fails,
we return [None], having removed any files made. *)
let render_pages tempfiles path_to_ghostscript gs_args pnums =
  let pnums = Array.of_list pnums in
  let n = Array.length pnums in
  let nchunks = min n (2 * max 1 !Pdfutil.max_domains) in
  let chunks =
    Array.init nchunks
      (fun c ->
         let first = c * n / nchunks and next = (c + 1) * n / nchunks in
         let tmp = Filename.temp_file "cpdf" ".png" in
         let prefix = Filename.remove_extension tmp in
         let pages = Array.sub pnums first (next - first) in
         let names = Array.mapi (fun i _ -> prefix ^ "-" ^ string_of_int (i + 1) ^ ".png") pages in
           tempfiles := tmp :: Array.to_list names @ !tempfiles;
           (tmp, prefix, pages, names))
  in
  let render (_, prefix, pages, names) =
    let pagelist = gs_pagelist (Array.to_list pages) in
    let k = Array.length pages in
    let made = ref 0 in
      if run_gs path_to_ghostscript (gs_args (gs_escape_filename prefix ^ "-%d.png") pagelist) then
        while !made < k && Sys.file_exists names.(!made) do incr made done;
      if !made = k && not (Sys.file_exists (prefix ^ "-" ^ string_of_int (k + 1) ^ ".png")) then true else
        begin
          (* Remove whatever this process made, and render one page per call. *)
          let i = ref 1 in
            while Sys.file_exists (prefix ^ "-" ^ string_of_int !i ^ ".png") do
              Sys.remove (prefix ^ "-" ^ string_of_int !i ^ ".png");
              incr i
            done;
            Array.for_all2
              (fun pnum name -> run_gs path_to_ghostscript (gs_args (gs_escape_filename name) (string_of_int pnum)))
              pages names
        end
  in
    let results = Pdfutil.parallel_map render chunks in
    let remove_quietly f = try Sys.remove f with Sys_error _ -> () in
    Array.iter (fun (tmp, _, _, _) -> remove_quietly tmp) chunks;
    tempfiles := keep (fun f -> not (Array.exists (fun (tmp, _, _, _) -> tmp = f) chunks)) !tempfiles;
    if not (Array.for_all (function Ok true -> true | _ -> false) results) then begin
      Array.iter (fun (_, _, _, names) -> Array.iter remove_quietly names) chunks;
      None
    end else
      let files = Hashtbl.create n in
        Array.iter (fun (_, _, pages, names) -> Array.iter2 (Hashtbl.replace files) pages names) chunks;
        Some files

(* Report failure, remove the temporary PDF, and exit. *)
let rasterization_failed ?(reason = "") tmppdf =
  Pdfe.log ("Rasterization failed" ^ reason ^ "\n");
  (try Sys.remove tmppdf with Sys_error _ -> ());
  exit 2

(* Call out to GhostScript to rasterize. Read back in and replace the page contents with the resultant PNG. *)
let rasterize tempfiles path_to_ghostscript gs_quiet remake ?subformat ?title antialias downsample device res annots quality pdf range =
  if path_to_ghostscript = "" then begin
    Pdfe.log "Please supply path to gs with -gs\n";
    exit 2
  end;
  let tmppdf = Filename.temp_file "cpdf" ".pdf" in
  tempfiles := tmppdf::!tempfiles;
  Pdfwrite.pdf_to_file (Pdf.deep_copy pdf) tmppdf;
  let antialias_args, gs_res =
    if downsample then ["-dDownScaleFactor=4"], res *. 4. else
      let bits = if antialias then "4" else "1" in
        ["-dTextAlphaBits=" ^ bits; "-dGraphicsAlphaBits=" ^ bits], res
  in
  let gs_args output pagelist =
    (if gs_quiet then ["-dQUIET"] else []) @
    antialias_args @
    ["-dBATCH"; "-dNOPAUSE"; "-sDEVICE=" ^ device; "-dUseCropBox"; "-dShowAnnots=" ^ string_of_bool annots;
     "-dJPEGQ=" ^ string_of_int quality; "-sOutputFile=" ^ output; "-sPageList=" ^ pagelist;
     "-r" ^ string_of_float gs_res; tmppdf]
  in
  let endpage = Pdfpage.endpage pdf in
  let files =
    match render_pages tempfiles path_to_ghostscript gs_args (keep (fun pnum -> mem pnum range) (ilist 1 endpage)) with
    | Some files -> files
    | None -> rasterization_failed tmppdf
  in
  let pdf = Pdfpage.change_pages true pdf
    (map2
      (fun page pnum ->
        if not (mem pnum range) then page else
        let tmpout = Hashtbl.find files pnum in
        let data = Pdfio.bytes_of_string (Pdfutil.contents_of_file tmpout) in
        Sys.remove tmpout;
        let image, _ = (if device = "jpeg" || device = "jpeggray" then Cpdfimage.obj_of_jpeg_data else Cpdfimage.obj_of_png_data ~importing:false pdf) data in
        let imageobj = Pdf.addobj pdf image in
        let w, h =
          match device with
          | "jpeg" | "jpeggray" -> Cpdfjpeg.jpeg_dimensions data
          | _ -> let png = Cpdfpng.read_png ~importing:false (Pdfio.input_of_bytes data) in (png.Cpdfpng.width, png.Cpdfpng.height)
        in
        let w, h =
          match page.Pdfpage.rotate with
          | Pdfpage.Rotate90 | Pdfpage.Rotate270 -> h, w
          | _ -> w, h
        in
        let w, h = if downsample then w * 4, h * 4 else w, h in
        let (minx, miny, maxx, maxy) =
          Pdf.parse_rectangle
            pdf
            (match Pdf.lookup_direct pdf "/CropBox" page.Pdfpage.rest with
             | Some r -> r
             | None -> page.Pdfpage.mediabox)
        in
        let rotation = rad_of_deg (float_of_int (Pdfpage.int_of_rotation page.Pdfpage.rotate)) in
        let tx, ty =
          match page.Pdfpage.rotate with
          | Pdfpage.Rotate0 -> (minx, miny)
          | Pdfpage.Rotate270 -> (minx, miny +. (maxy -. miny))
          | Pdfpage.Rotate90 -> (minx +. (maxx -. minx), miny)
          | Pdfpage.Rotate180 -> (minx +. (maxx -. minx), miny +. (maxy -. miny))
        in
        let ops =
          [Pdfops.Op_cm
             (Pdftransform.matrix_of_transform
               [Pdftransform.Translate (tx, ty);
                Pdftransform.Scale ((0., 0.), float_of_int w *. 72. /. gs_res, float_of_int h *. 72. /. gs_res);
                Pdftransform.Rotate ((0., 0.), rotation)]);
           Pdfops.Op_BMC "/Artifact";
           Pdfops.Op_Do "/I0";
           Pdfops.Op_EMC]
        in
        {page with Pdfpage.content = [Pdfops.stream_of_ops ops];
                   Pdfpage.resources = Pdf.Dictionary [("/XObject", Pdf.Dictionary [("/I0", Pdf.Indirect imageobj)])]})
      (Pdfpage.pages_of_pagetree pdf)
      (ilist 1 endpage))
  in
    let removed = Hashtbl.create (Hashtbl.length files) in
    Hashtbl.iter (fun _ f -> Hashtbl.replace removed f ()) files;
    tempfiles := keep (fun f -> not (Hashtbl.mem removed f)) !tempfiles;
    let pdf = if annots then Cpdfannot.remove_annotations range pdf else pdf in
    Sys.remove tmppdf;
    (* Post-processing for remake. If remake is true, we build a new blank PDF
    in the correct format and copy the pages across... *)
    let pdf =
      if remake then
        let blank =
          match subformat with
          | Some Cpdfua.PDFUA1 ->
              begin match title with None -> error "Provide -title" | _ -> () end;
              Cpdfua.create_pdfua1 (unopt title) Pdfpaper.a4 1
          | Some Cpdfua.PDFUA2 ->
              begin match title with None -> error "Provide -title" | _ -> () end;
              Cpdfua.create_pdfua2 (unopt title) Pdfpaper.a4 1
          | None ->
              Cpdfcreate.blank_document_paper Pdfpaper.a4 1
        in
          let renumbered = Pdf.renumber_pdfs [pdf; blank] in
          let pdf, blank = hd renumbered, hd (tl renumbered) in
          let pages = Pdfpage.pages_of_pagetree pdf in
          let imageobjs =
            map
              (fun page ->
                match Pdf.lookup_direct pdf "/XObject" page.Pdfpage.resources with
                | Some (Pdf.Dictionary [(_, Pdf.Indirect i)]) -> i
                | _ -> 0)
              pages
          in
          let contentobjs =
            map
              (fun page ->
                match page.Pdfpage.content with
                | [Pdf.Indirect i] -> i
                | _ -> 0)
              pages
          in
            iter (fun n -> Pdf.addobj_given_num blank (n, Pdf.lookup_obj pdf n)) (imageobjs @ contentobjs);
            let blank = Pdfpage.change_pages false blank pages in
              Cpdfannot.copy_annotations (ilist 1 (Pdfpage.endpage pdf)) pdf blank;
              blank
      else
        pdf
    in
      pdf

(* Move a file, copying it if it cannot be renamed, e.g. because it is on
another file system. *)
let move_file src dst =
  try Sys.rename src dst with Sys_error _ ->
    Pdfutil.contents_to_file ~filename:dst (Pdfutil.contents_of_file src);
    Sys.remove src

(* True if Ghostscript would take [s], given to -sOutputFile, literally as a
file name: no % format specifiers, and not a pipe or standard output. *)
let gs_literal_filename s =
  s <> "" && s <> "-" && s.[0] <> '|' && not (String.contains s '%')

(* If the directory of output file [out] is missing, or is not a directory,
say so. Pipes, standard output, and directories containing % (which
Ghostscript may treat as a format) are not checked. *)
let output_dir_problem out =
  let d = Filename.dirname out in
    if out = "" || out = "-" || out.[0] = '|' || String.contains d '%' then None
    else if not (Sys.file_exists d) then Some (": output directory " ^ d ^ " not found")
    else if not (Sys.is_directory d) then Some (": " ^ d ^ " is not a directory")
    else None

let write_images tempfiles path_to_ghostscript gs_quiet device res quality boxname annots antialias downsample spec pdf range =
  if path_to_ghostscript = "" then begin
    Pdfe.log "Please supply path to gs with -gs\n";
    exit 2
  end;
  let tmppdf = Filename.temp_file "cpdf" ".pdf" in
  tempfiles := tmppdf::!tempfiles;
  Pdfwrite.pdf_to_file (Pdf.deep_copy pdf) tmppdf;
  let endpage = Pdfpage.endpage pdf in
  let pnums = keep (fun pnum -> mem pnum range) (ilist 1 endpage) in
  if pnums <> [] then
    begin match boxname with Some b -> Cpdfutil.check_injectible b | None -> () end;
  let antialias_args, gs_res =
    if downsample then ["-dDownScaleFactor=4"], res *. 4. else
      let bits = if antialias then "4" else "1" in
        ["-dTextAlphaBits=" ^ bits; "-dGraphicsAlphaBits=" ^ bits], res
  in
  let gs_args output pagelist =
    (if gs_quiet then ["-dQUIET"] else []) @
    (match boxname with None -> [] | Some b -> ["-dUse" ^ implode (tl (explode b))]) @
    antialias_args @
    ["-dBATCH"; "-dNOPAUSE"; "-sDEVICE=" ^ device; "-dShowAnnots=" ^ string_of_bool annots;
     "-dJPEGQ=" ^ string_of_int quality; "-sOutputFile=" ^ output; "-sPageList=" ^ pagelist;
     "-r" ^ string_of_float gs_res; tmppdf]
  in
  let outs = map (fun pnum -> (pnum, Cpdfbookmarks.name_of_spec Cpdfmetadata.UTF8 [] pdf 0 spec pnum "" 0 0)) pnums in
  let names = map snd outs in
  begin match option_map output_dir_problem names with
  | reason::_ -> rasterization_failed ~reason tmppdf
  | [] -> ()
  end;
  let distinct =
    let seen = Hashtbl.create (length names) in
      List.for_all (fun n -> not (Hashtbl.mem seen n) && (Hashtbl.add seen n (); true)) names
  in
    if List.for_all gs_literal_filename names && distinct then
      (* Render in parallel to temporary files, then move each to its place. *)
      let files =
        match render_pages tempfiles path_to_ghostscript gs_args pnums with
        | Some files -> files
        | None -> rasterization_failed tmppdf
      in
        begin try
          iter (fun (pnum, out) -> move_file (Hashtbl.find files pnum) out) outs
        with
          Sys_error _ ->
            Hashtbl.iter (fun _ f -> try Sys.remove f with Sys_error _ -> ()) files;
            rasterization_failed tmppdf
        end;
        let removed = Hashtbl.create (Hashtbl.length files) in
          Hashtbl.iter (fun _ f -> Hashtbl.replace removed f ()) files;
          tempfiles := keep (fun f -> not (Hashtbl.mem removed f)) !tempfiles
    else
      (* Output names Ghostscript would interpret, or repeated names: one call
      per page, in order, with the name given to Ghostscript as it is. *)
      iter
        (fun (pnum, out) ->
           if not (run_gs path_to_ghostscript (gs_args out (string_of_int pnum))) then
             rasterization_failed tmppdf)
        outs;
  Sys.remove tmppdf
