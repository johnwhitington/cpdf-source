open Pdfutil
open Pdfio
open Cpdferror
open Cpdfutil

let debug_image_processing = ref false

(* An external command to be run later, perhaps in parallel with others, and
what to do with its exit code afterwards. [temps] are the temporary files it
uses, removed if the job is abandoned. [size] is the size of its input. *)
type job =
  {command : string;
   finish : int -> unit;
   temps : string list;
   size : int}

(* Messages printed while processing images. While [process] is running, the
messages for each object are kept in a buffer and printed in order, so that
running external commands in parallel does not change the output. *)
let msg_buffer : Buffer.t option ref = ref None

(* While [with_deferred_jobs] (below) has jobs queued, output is queued behind
them: standard output, raw standard error, and calls to [Pdfe.log]. *)
type deferred_item =
  | Out of string
  | Err of string
  | Log of string
  | Deferred of job

let deferred_active = ref false
let deferred_queue : deferred_item list ref = ref [] (* reversed *)

let msg s =
  match !msg_buffer with
  | Some b -> Buffer.add_string b s
  | None ->
      if !deferred_active && !deferred_queue <> []
        then deferred_queue := Out s :: !deferred_queue
        else flprint s

let msgf fmt = Printf.ksprintf msg fmt

let show_command x =
  match Sys.getenv_opt "CPDF_SHOW_EXT" with
  | Some "true" -> msg ("\n" ^ x ^ "\n")
  | _ -> ()

let image_command x =
  show_command x;
  Sys.command x

let job command ~temps finish =
  show_command command;
  let size = match temps with f::_ -> (try (Unix.stat f).Unix.st_size with Unix.Unix_error _ -> 0) | [] -> 0 in
    Some {command; finish; temps; size}

let remove_quietly f = try Sys.remove f with Sys_error _ -> ()

(* Run a shell command, returning its exit code as Sys.command does. We use
Unix.system for commands run in parallel: on macOS, Sys.command's system()
runs only one command at a time across threads. *)
let shell_command c =
  match Unix.system c with
  | Unix.WEXITED n -> n
  | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> 255

(* Run [step] for each item, in order. Each step does its work on the main
domain, possibly returning a job. The jobs' commands are run in parallel, in
batches, and their [finish] functions called on the main domain in order. Each
step's messages, and its job's, are printed in order. An exception from a step
or a job is raised once everything before it is finished, as if the steps and
jobs had been run one after another. *)
let max_pending_bytes = 64 * 1024 * 1024
let max_pending_jobs = 256

let run_steps (iter_steps : ((unit -> job option) -> unit) -> unit) =
  let pending = ref [] in
  let pending_bytes = ref 0 in
  let pending_jobs = ref 0 in
  let print b = flprint (Buffer.contents b) in
  let run_pending () =
    let items = Array.of_list (rev !pending) in
    pending := [];
    pending_bytes := 0;
    pending_jobs := 0;
    (* Each command's standard error goes to a file, replayed when the job is
    finished, so it appears where it would have if the commands had been run
    one after another. *)
    let jobs =
      Array.of_list
        (option_map
          (function (_, Some j) -> Some (j, Filename.temp_file "cpdf" "stderr") | _ -> None)
          (Array.to_list items))
    in
    let codes = Pdfutil.parallel_map (fun (j, err) -> shell_command (j.command ^ " 2>" ^ Filename.quote err)) jobs in
    let k = ref 0 in
    let i = ref 0 in
      try
        while !i < Array.length items do
          let b, job = items.(!i) in
            print b;
            begin match job with
            | None -> ()
            | Some j ->
                let code = codes.(!k) in
                let err = snd jobs.(!k) in
                  incr k;
                  prerr_string (try contents_of_file err with Sys_error _ -> "");
                  flush stderr;
                  remove_quietly err;
                  match code with Ok c -> j.finish c | Error e -> raise e
            end;
            incr i
        done
      with e ->
        for x = !i + 1 to Array.length items - 1 do
          match snd items.(x) with Some j -> iter remove_quietly j.temps | None -> ()
        done;
        Array.iteri (fun x (_, err) -> if x >= !k then remove_quietly err) jobs;
        raise e
  in
  let step f =
    let b = Buffer.create 80 in
    msg_buffer := Some b;
    match f () with
    | exception e ->
        msg_buffer := None;
        run_pending ();
        print b;
        raise e
    | None when !pending = [] ->
        msg_buffer := None;
        print b
    | job ->
        msg_buffer := None;
        pending := (b, job) :: !pending;
        begin match job with
        | Some j -> pending_bytes += j.size; pending_jobs += 1
        | None -> ()
        end;
        if !pending_bytes >= max_pending_bytes || !pending_jobs >= max_pending_jobs then run_pending ()
  in
    begin try iter_steps step with e -> msg_buffer := None; raise e end;
    run_pending ()

(* Deferred jobs, for operations whose external commands do not fit one per
step. While [with_deferred_jobs f] is running [f], [run_or_defer] queues a
command instead of running it, and any output after that (from [msg],
[deferred_eprint] or [Pdfe.log]) is queued behind it. When the queue is
flushed, the commands are run in parallel. Then, in order, each command's
standard error is replayed and its finish function called, and the queued
output is printed, so output is as if each command had been run when it was
queued. Call [flush_deferred] before anything which reads the results of queued
commands, and [deferred_claim] with the names of files about to be written. *)
let deferred_bytes = ref 0
let deferred_jobs = ref 0
let deferred_names : (string, unit) Hashtbl.t = Hashtbl.create 16
let saved_logger = ref Pdfe.default
let saved_suppress = ref false

(* Log through the real logger, with duplicate suppression as configured. *)
let real_log s =
  let l = !Pdfe.logger and sup = !Pdfe.suppress_adjacent_duplicates in
    Pdfe.logger := !saved_logger;
    Pdfe.suppress_adjacent_duplicates := !saved_suppress;
    Fun.protect
      ~finally:(fun () -> Pdfe.logger := l; Pdfe.suppress_adjacent_duplicates := sup)
      (fun () -> Pdfe.log s)

let queue_logger s =
  if !deferred_queue <> [] then deferred_queue := Log s :: !deferred_queue else real_log s

let deferred_eprint s =
  if !deferred_active && !deferred_queue <> []
    then deferred_queue := Err s :: !deferred_queue
    else (prerr_string s; flush stderr)

let flush_deferred () =
  if !deferred_queue <> [] then
    begin
      let items = Array.of_list (rev !deferred_queue) in
      deferred_queue := [];
      deferred_bytes := 0;
      deferred_jobs := 0;
      Hashtbl.clear deferred_names;
      if length (keep (function Deferred _ -> true | _ -> false) (Array.to_list items)) = 1 then
        (* A single job is just run in its place, as if not deferred. *)
        Array.iter
          (function
           | Out s -> flprint s
           | Err s -> prerr_string s; flush stderr
           | Log s -> real_log s
           | Deferred j -> j.finish (shell_command j.command))
          items
      else
      let jobs =
        Array.of_list
          (option_map
            (function Deferred j -> Some (j, Filename.temp_file "cpdf" "stderr") | _ -> None)
            (Array.to_list items))
      in
      let codes = Pdfutil.parallel_map (fun (j, err) -> shell_command (j.command ^ " 2>" ^ Filename.quote err)) jobs in
      let k = ref 0 in
        Fun.protect
          ~finally:(fun () -> Array.iteri (fun x (_, err) -> if x >= !k then remove_quietly err) jobs)
          (fun () ->
            Array.iter
              (function
               | Out s -> flprint s
               | Err s -> prerr_string s; flush stderr
               | Log s -> real_log s
               | Deferred j ->
                   let code = codes.(!k) and err = snd jobs.(!k) in
                     incr k;
                     prerr_string (try contents_of_file err with Sys_error _ -> "");
                     flush stderr;
                     remove_quietly err;
                     match code with Ok c -> j.finish c | Error e -> raise e)
              items)
    end

(* Flush first if any of these files is the subject of a queued job. *)
let deferred_claim names =
  if !deferred_active && List.exists (Hashtbl.mem deferred_names) names then flush_deferred ()

(* Run a command now, or queue it. [outputs] are the files it reads or writes. *)
let run_or_defer ~outputs command finish =
  show_command command;
  if not !deferred_active then finish (Sys.command command) else
    begin
      deferred_claim outputs;
      let size = match outputs with f::_ -> (try (Unix.stat f).Unix.st_size with Unix.Unix_error _ -> 0) | [] -> 0 in
        deferred_queue := Deferred {command; finish; temps = outputs; size} :: !deferred_queue;
        iter (fun n -> Hashtbl.replace deferred_names n ()) outputs;
        deferred_bytes += size;
        deferred_jobs += 1;
        if !deferred_bytes >= max_pending_bytes || !deferred_jobs >= max_pending_jobs then flush_deferred ()
    end

(* An exit while jobs are queued, e.g. from Cpdfutil.check_injectible, first
runs them, as they would have been run already. *)
let () = at_exit (fun () -> if !deferred_active then (try flush_deferred () with _ -> ()))

let with_deferred_jobs f =
  saved_logger := !Pdfe.logger;
  saved_suppress := !Pdfe.suppress_adjacent_duplicates;
  Pdfe.logger := queue_logger;
  Pdfe.suppress_adjacent_duplicates := false;
  deferred_active := true;
  Fun.protect
    ~finally:(fun () ->
      deferred_active := false;
      Pdfe.logger := !saved_logger;
      Pdfe.suppress_adjacent_duplicates := !saved_suppress)
    (fun () ->
      match f () with
      | x -> flush_deferred (); x
      | exception e -> flush_deferred (); raise e)

let complain_jbig2enc path =
  if path = "" then error "Specify jbig2enc location with -jbig2enc"

let complain_convert path =
  if path = "" then error "Specify magick location with -im"

let magick_color c =
  let expand n = Printf.sprintf "%i%%" (int_of_float (n *. 100.)) in
    match c with
    | Grey g -> Printf.sprintf "gray(%s)" (expand g)
    | RGB (r, g, b) -> Printf.sprintf "rgb(%s, %s, %s)" (expand r) (expand g) (expand b)
    | CMYK (c, y, m, k) -> Printf.sprintf "cmyk(%s, %s, %s, %s)" (expand c) (expand y) (expand m) (expand k)

let rec magick_color_1bpp = function
  | Grey g -> if g > 0.5 then "white" else "black"
  | RGB (r, g, b) -> magick_color_1bpp (Grey ((r +. g +. b) /. 3.))
  | CMYK (c, m, y, k) -> magick_color_1bpp (RGB ((1. -. c) *. (1. -. k), (1. -. m) *. (1. -. k), (1. -. y) *. (1. -. k)))

let remove x =
  try (*Printf.printf "%s\n" x;*) Sys.remove x with _ -> ()

let pnm_white ch = output_char ch ' '
let pnm_newline ch = output_char ch '\n'
let pnm_output_string = Stdlib.output_string
 
let pnm_header ch w h =
  pnm_white ch;
  pnm_output_string ch (string_of_int w);
  pnm_white ch;
  pnm_output_string ch (string_of_int h);
  pnm_white ch

let pnm_to_channel_24 ch w h s =
  pnm_output_string ch "P6";
  pnm_header ch w h;
  pnm_output_string ch "255";
  pnm_newline ch;
  bytes_to_output_channel ch s

(* The image in PDF format will 4 bits for each, but padded to a whole byte at
   end of image line. We need to convert to 8 bits per sample with no padding at
   the end of image line. *)
let pnm_to_channel_4bpp ch w h s =
  pnm_output_string ch "P5";
  pnm_header ch w h;
  pnm_output_string ch "15";
  pnm_newline ch;
  let o, odata = input_output_of_bytes (w * h) in
  let bs = bitbytes_of_input (input_of_bytes s) in
    for y = 1 to h do
      for x = 1 to w do
        o.output_byte (getval_31 bs 4)
      done;
      align bs
    done;
    bytes_to_output_channel ch (extract_bytes_from_input_output o odata)

let pnm_to_channel_8 ch w h s =
  pnm_output_string ch "P5";
  pnm_header ch w h;
  pnm_output_string ch "255";
  pnm_newline ch;
  bytes_to_output_channel ch s

let pnm_to_channel_1_inverted ch w h s =
  pnm_output_string ch "P4";
  pnm_header ch w h;
  pnm_newline ch;
  let inverted = Pdfio.copybytes s in
    Pdfio.bytes_selfmap lnot inverted;
    bytes_to_output_channel ch inverted

let cmyk_to_channel_32 ch w h s =
  bytes_to_output_channel ch s

let cmyk_to_channel_32_invert ch w h s =
  let inverted = Pdfio.copybytes s in
    Pdfio.bytes_selfmap (fun x -> 255 - x) inverted;
    bytes_to_output_channel ch inverted

let jbig2_serial = ref 0

let jbig2_globals = null_hash ()

let write_stream name stream =
  deferred_claim [name];
  let fh = open_out_bin name in
    Pdfio.bytes_to_output_channel fh stream;
    close_out fh

let write_image ~raw ?path_to_p2p ?path_to_im pdf resources name image =
  Cpdfutil.check_injectible name;
  match Pdfimage.get_image_24bpp pdf resources image with
  | Pdfimage.JPEG (stream, _) -> write_stream (name ^ ".jpg") stream
  | Pdfimage.JPEG2000 (stream, _) -> write_stream (name ^ ".jpx") stream
  | Pdfimage.JBIG2 (stream, _, global) ->
      begin match global with
      | None ->
          (*Printf.printf "JBIG2: No global, writing plain\n";*)
          write_stream (name ^ ".jbig2") stream
      | Some g ->
          (*Printf.printf "JBIG2: there is a global\n";*)
          let go () =
            let serial, _ = Hashtbl.find jbig2_globals g in
              write_stream (name ^ ".jbig2__" ^ string_of_int serial) stream
          in
            try go () with Not_found ->
              jbig2_serial += 1;
              let globaldata =
                let obj = Pdf.lookup_obj pdf g in
                  Pdfcodec.decode_pdfstream_until_unknown pdf obj;
                  match obj with | Pdf.Stream {contents = (_, Got b)} -> Some b | _ -> None
              in
                match globaldata with
                | Some d ->
                    Hashtbl.add jbig2_globals g (!jbig2_serial, d);
                    let filename = Filename.concat (Filename.dirname name) (string_of_int !jbig2_serial ^ ".jbig2global") in
                      write_stream filename d;
                      go ()
                | None ->
                    Pdfe.log "Could not extract JBIG2Globals. Skipping this image."
      end
  | Pdfimage.Raw (w, h, Pdfimage.BPP24, stream) ->
      let pnm = name ^ ".pnm" in
      let png = name ^ ".png" in
      deferred_claim (if raw then [pnm] else [pnm; png]);
      let fh = open_out_bin pnm in
        pnm_to_channel_24 fh w h stream;
        close_out fh;
        (* If raw, the .pnm is the output, whichever tools are available. *)
        if not raw then
        begin match path_to_p2p with
        | None ->
          begin match path_to_im with
            None ->
              Pdfe.log "Neither pnm2png nor imagemagick found. Specify with -p2p or -im\n"
          | Some path_to_im ->
            run_or_defer ~outputs:[pnm; png] (Filename.quote_command path_to_im [pnm; png])
              (function
               | 0 -> remove pnm
               | _ ->
                 Pdfe.log "Call to imagemagick failed: did you specify -p2p or -im correctly?\n";
                 remove pnm)
          end
        | Some path_to_p2p ->
          run_or_defer ~outputs:[pnm; png] (Filename.quote_command path_to_p2p ~stdout:png ["-gamma"; "0.45"; "-quiet"; pnm])
            (function
             | 0 -> remove pnm
             | _ ->
                 Pdfe.log "Call to pnmtopng failed: did you specify -p2p correctly?\n";
                 remove pnm)
        end
  | _ ->
      Pdfe.log (Printf.sprintf "Unsupported image type when extracting image %s " name)

let written = ref []

let combine_image_and_mask ?path_to_im name maskname stem =
  (* Look for name.pnm, name.png or name.jpg, and maskname.pnm or maskname.png.
  A .pnm is present only if it was not to be converted, for example with -raw.
  If so, any .png is from an earlier run. Make name-maskname-combined.png *)
  flush_deferred ();
  let full_name =
    if Sys.file_exists (name ^ ".pnm") then name ^ ".pnm"
    else if Sys.file_exists (name ^ ".png") then name ^ ".png"
    else name ^ ".jpg"
  in
  let mask_name =
    if Sys.file_exists (maskname ^ ".pnm") then maskname ^ ".pnm" else maskname ^ ".png"
  in
  match path_to_im with
  | None -> error "combine_image_and_mask: imagemagick not found"
  | Some path_to_im ->
      let out =
        image_command
          (Filename.quote_command path_to_im
            [full_name; mask_name; "-compose"; "CopyOpacity"; "-composite";
             Filename.dirname stem  ^ Filename.dir_sep ^ Filename.basename name ^ "-" ^ Filename.basename maskname ^ "-combined" ^ ".png"])
      in
        if out > 0 then Pdfe.log "could not combine image and mask"

let extract_images_inner ~readname ?name ~raw ?path_to_p2p ?path_to_im serial pdf resources stem pnum images =
  let names =
    map
      (fun image ->
         match name with Some s -> s | None ->
           (* Abuse @S *)
           let stem = string_replace_all "%objnum" "@S" stem in
             Cpdfbookmarks.name_of_spec
               [] pdf 0 (stem ^ "-p" ^ string_of_int pnum)
               (let r = !serial in serial := !serial + 1; r) "" (match image with Pdf.Indirect i -> i | _ -> 0) 0)
      images
  in
    readname := names @ !readname;
    iter2 (write_image ~raw ?path_to_p2p ?path_to_im pdf resources) names images

(* Extract images, then any soft masks they have, merging each pair if asked. *)
let extract_images_and_masks ~merge_masks ~raw ?path_to_p2p ?path_to_im serial pdf resources stem pnum images =
  let name = ref [] in
  let maskname = ref [] in
    extract_images_inner ~readname:name ~raw ?path_to_p2p ?path_to_im serial pdf resources stem pnum images;
    iter
      (fun d ->
         match Pdf.direct pdf d with
         | Pdf.Stream {contents = (Pdf.Dictionary dict, _)} ->
             begin match lookup "/SMask" dict with
             | Some (Pdf.Indirect i) ->
                 extract_images_inner ~readname:maskname ~raw ?path_to_p2p ?path_to_im serial pdf (Pdf.Dictionary []) (stem ^ "-smask") pnum [Pdf.Indirect i]
             | _ ->
                 maskname := "NONE"::!maskname
             end
         | _ -> maskname := "NONE"::!maskname)
      (rev images);
    if merge_masks then
      iter2
        (fun name maskname -> if maskname <> "NONE" then combine_image_and_mask ?path_to_im name maskname stem)
        !name !maskname

(* The transparency groups of any soft masks in the /ExtGState entries of some
resources. These are form xobjects, but need not be listed under /XObject. *)
let softmask_groups pdf resources =
  match Pdf.lookup_direct pdf "/ExtGState" resources with
  | Some (Pdf.Dictionary gss) ->
      option_map
        (fun (_, gs) ->
           match Pdf.lookup_direct pdf "/SMask" gs with
           | Some (Pdf.Dictionary d) ->
               begin match lookup "/G" d with
               | Some (Pdf.Indirect i) -> Some (Pdf.Indirect i)
               | _ -> None
               end
           | _ -> None)
        gss
  | _ -> []

(* As above, but only those not already in [seen], which is updated. Groups are
often shared, and may refer to themselves through shared resources. *)
let new_softmask_groups seen pdf resources =
  keep
    (fun g -> if Hashtbl.mem seen g then false else (Hashtbl.add seen g (); true))
    (softmask_groups pdf resources)

let rec extract_images_form_xobject ~merge_masks ~raw ?path_to_p2p ?path_to_im dedup dedup_per_page pdf seen serial stem pnum form =
  let resources =
    match Pdf.lookup_direct pdf "/Resources" form with
      Some (Pdf.Dictionary d) -> Pdf.Dictionary d
    | _ -> Pdf.Dictionary []
  in
    let images, forms =
      let xobjects =
        match Pdf.lookup_direct pdf "/XObject" resources with
        | Some (Pdf.Dictionary elts) -> map snd elts
        | _ -> []
      in
        (* Remove any already in !written. Add any remaining to !written, if !args.dedup or !args.dedup_page *)
        let images, forms = List.partition (fun o -> Pdf.lookup_direct pdf "/Subtype" o = Some (Pdf.Name "/Image")) xobjects in
        let already_written, images = List.partition (function Pdf.Indirect n -> mem n !written | _ -> false) images in
          if dedup || dedup_per_page then
            written := (option_map (function Pdf.Indirect n -> Some n | _ -> None) images) @ !written;
          images, forms @ new_softmask_groups seen pdf resources
    in
      iter (extract_images_form_xobject ~merge_masks ~raw ?path_to_p2p ?path_to_im dedup dedup_per_page pdf seen serial stem pnum) forms;
      extract_images_and_masks ~merge_masks ~raw ?path_to_p2p ?path_to_im serial pdf resources stem pnum images

let extract_inline_images ~raw ?path_to_p2p ?path_to_im pdf page pnum serial stem =
  iter
    (function
     | Pdfops.InlineImage (dict, _, data) ->
         let newdict = Pdf.add_dict_entry dict "/Length" (Pdf.Integer (bytes_size data)) in
         let fakeobj = Pdf.Stream {contents = newdict, Pdf.Got data} in
         (* Abuse @S as above. *)
         let stem = string_replace_all "%objnum" "@S" stem in
         let name =
           Cpdfbookmarks.name_of_spec
             [] pdf 0 (stem ^ "-p" ^ string_of_int pnum ^ "-inline")
             (let r = !serial in serial := !serial + 1; r) "" 0 0
         in
           write_image ~raw ?path_to_p2p ?path_to_im pdf page.Pdfpage.resources name fakeobj
     | _ -> ())
    (Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content)

let extract_inline_images_form ~raw ?path_to_p2p ?path_to_im pdf pnum serial stem form =
  let fakepage =
    {Pdfpage.content = [form];
     Pdfpage.mediabox = Pdf.Array [Pdf.Integer 0; Pdf.Integer 0; Pdf.Integer 0; Pdf.Integer 0];
     Pdfpage.resources = begin match Pdf.lookup_direct pdf "/Resources" form with Some d -> d | None -> Pdf.Dictionary [] end;
     Pdfpage.rotate = Pdfpage.Rotate0;
     Pdfpage.rest = Pdf.Dictionary []}
  in
    extract_inline_images ~raw ?path_to_p2p ?path_to_im pdf fakepage pnum serial stem

let extract_images ~merge_masks ~inline ?(raw=false) ?path_to_p2p ?path_to_im dedup dedup_per_page pdf range stem =
  with_deferred_jobs (fun () ->
  Hashtbl.clear jbig2_globals;
  jbig2_serial := 0;
  if dedup || dedup_per_page then written := [];
  let pdf_pages = Pdfpage.pages_of_pagetree pdf in
    let pages =
      option_map
        (function (i, pdf_pages) -> if mem i range then Some pdf_pages else None)
        (combine (indx pdf_pages) pdf_pages)
    in
      let serial = ref 0 in
        iter2
          (fun page pnum ->
             if !Cpdfutil.progress then deferred_eprint (string_of_int pnum);
             if dedup_per_page then written := [];
             let xobjects =
               match Pdf.lookup_direct pdf "/XObject" page.Pdfpage.resources with
               | Some (Pdf.Dictionary elts) -> map snd elts
               | _ -> []
             in
               let images = keep (fun o -> Pdf.lookup_direct pdf "/Subtype" o = Some (Pdf.Name "/Image")) xobjects in
               let already_written, images = List.partition (function Pdf.Indirect n -> mem n !written | _ -> false) images in
               if dedup || dedup_per_page then
                 written := (option_map (function Pdf.Indirect n -> Some n | _ -> None) images) @ !written;
               let forms = keep (fun o -> Pdf.lookup_direct pdf "/Subtype" o = Some (Pdf.Name "/Form")) xobjects in
               let seen = null_hash () in
               let forms = forms @ new_softmask_groups seen pdf page.Pdfpage.resources in
                 extract_images_and_masks ~merge_masks ~raw ?path_to_p2p ?path_to_im serial pdf page.Pdfpage.resources stem pnum images;
                 iter (extract_images_form_xobject ~merge_masks ~raw ?path_to_p2p ?path_to_im dedup dedup_per_page pdf seen serial stem pnum) forms;
                 if inline then
                   begin
                     extract_inline_images ~raw ?path_to_p2p ?path_to_im pdf page pnum serial stem;
                     iter (extract_inline_images_form ~raw ?path_to_p2p ?path_to_im pdf pnum serial stem) forms;
                   end;
                 if !Cpdfutil.progress then deferred_eprint ".")
          pages
          (indx pages);
          if !Cpdfutil.progress then deferred_eprint "\n")

let extract_single_image ~merge_masks ?(raw=false) ?path_to_p2p ?path_to_im pdf objnum stem =
  (* Check the object is an image, since otherwise the error is obscure, such as
  "Malformed /Image width" for a stream which is not an image. *)
  begin match Pdf.direct pdf (Pdf.Indirect objnum) with
  | Pdf.Stream {contents = (d, _)} when Pdf.lookup_direct pdf "/Subtype" d = Some (Pdf.Name "/Image") -> ()
  | _ -> error (Printf.sprintf "-extract-single-image: object %i is not an image" objnum)
  end;
  let name = ref [] in
  let maskname = ref [] in
  extract_images_inner ~readname:name ~name:stem ~raw ?path_to_p2p ?path_to_im (ref 0) pdf (Pdf.Dictionary []) stem 0 [Pdf.Indirect objnum];
  begin match Pdf.direct pdf (Pdf.Indirect objnum) with
  | Pdf.Stream {contents = (Pdf.Dictionary dict, _)}->
      begin match lookup "/SMask" dict with
      | Some (Pdf.Indirect i) ->
          extract_images_inner ~readname:maskname ~name:(stem ^ "-smask") ~raw ?path_to_p2p ?path_to_im (ref 0) pdf (Pdf.Dictionary []) stem 0 [Pdf.Indirect i]
      | _ -> ()
      end
  | _ -> ()
  end;
  if merge_masks then
    begin match !name, !maskname with
    | [name], [maskname] ->
        combine_image_and_mask ?path_to_im name maskname stem
    | _ -> ()
    end

(* Image resolution *)
type xobj =
  | Image of int * int (* width, height *)
  | Form of Pdftransform.transform_matrix * Pdf.pdfobject * Pdf.pdfobject

let image_results = ref []

let rec image_resolution_page ~inline pdf page pagenum images =
  (*Printf.printf "image_resolution_page, inline = %b, pagenum = %i\n" inline pagenum;*)
  try
    let pageops = Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content
    and transform = ref [ref Pdftransform.i_matrix] in
      iter
        (function
         | Pdfops.Op_cm matrix ->
             begin match !transform with
             | [] -> raise (Failure "no transform")
             | _ -> (hd !transform) := Pdftransform.matrix_compose !(hd !transform) matrix
             end
         | Pdfops.InlineImage (dict, _, _) ->
             (*flprint "Found an inline image\n";*)
             if inline then
               begin
                 match Pdf.lookup_direct_orelse pdf "/Width" "/W" dict, Pdf.lookup_direct_orelse pdf "/Height" "/H" dict with
                 | Some (Pdf.Integer w), Some (Pdf.Integer h) ->
                     let trans (x, y) =
                       match !transform with
                       | [] -> raise (Failure "no transform")
                       | _ -> Pdftransform.transform_matrix !(hd !transform) (x, y)
                     in
                       let o = trans (0., 0.)
                       and x = trans (1., 0.)
                       and y = trans (0., 1.) in
                       let lx = Pdfunits.inches (distance_between o x) Pdfunits.PdfPoint in
                       let ly = Pdfunits.inches (distance_between o y) Pdfunits.PdfPoint in
                         let wdpi = float w /. lx
                         and hdpi = float h /. ly in
                           image_results := (pagenum, "/InlineImage", w, h, wdpi, hdpi, 0)::!image_results
                 | _ -> ()
               end
         | Pdfops.Op_Do xobject ->
             let trans (x, y) =
               match !transform with
               | [] -> raise (Failure "no transform")
               | _ -> Pdftransform.transform_matrix !(hd !transform) (x, y)
             in
               let o = trans (0., 0.)
               and x = trans (1., 0.)
               and y = trans (0., 1.)
               in
                 (*i Printf.printf "o = %f, %f, x = %f, %f, y = %f, %f\n" (fst o) (snd o) (fst x) (snd x) (fst y) (snd y); i*)
                 let rec lookup_image k = function
                   | [] -> None (* Known to fail with -inline. Not know why, but surpressing error for now. *)
                   | (_, a, _, _) as h::_ when a = k -> Some h
                   | _::t -> lookup_image k t 
                 in
                   begin match lookup_image xobject images with
                   | Some (pagenum, name, Form (xobj_matrix, content, resources), objnum) ->
                        let content =
                          (* Add in matrix etc. *)
                          let total_matrix = Pdftransform.matrix_compose xobj_matrix !(hd !transform) in
                            let ops =
                              Pdfops.Op_cm total_matrix::
                              Pdfops.parse_operators pdf resources [content]
                            in
                              Pdfops.stream_of_ops ops
                        in
                          let page =
                            {Pdfpage.content = [content];
                             Pdfpage.mediabox = Pdfpage.rectangle_of_paper Pdfpaper.a4;
                             Pdfpage.resources = resources;
                             Pdfpage.rotate = Pdfpage.Rotate0;
                             Pdfpage.rest = Pdf.Dictionary []}
                          in
                            let newpdf = Pdfpage.change_pages false pdf [page] in
                              image_resolution ~inline newpdf [1] pagenum
                   | Some (pagenum, name, Image (w, h), objnum) ->
                       let lx = Pdfunits.inches (distance_between o x) Pdfunits.PdfPoint in
                       let ly = Pdfunits.inches (distance_between o y) Pdfunits.PdfPoint in
                         let wdpi = float w /. lx
                         and hdpi = float h /. ly in
                         image_results := (pagenum, xobject, w, h, wdpi, hdpi, objnum)::!image_results;
                           (*Printf.printf "%i, %s, %i, %i, %f, %f\n" pagenum xobject w h wdpi hdpi;*)
                   | None -> ()
                   end
         | Pdfops.Op_q ->
             begin match !transform with
             | [] -> raise (Failure "Unbalanced q/Q ops")
             | h::t ->
                 let h' = ref Pdftransform.i_matrix in
                   h' := !h;
                   transform := h'::h::t
             end
         | Pdfops.Op_Q ->
             begin match !transform with
             | [] -> raise (Failure "Unbalanced q/Q ops")
             | _ -> transform := tl !transform
             end
         | _ -> ())
        pageops
    with
      e -> Printf.printf "Error %s\n" (Printexc.to_string e); flprint "\n"

and image_resolution ~inline pdf range real_pagenum =
  let images = ref [] in
    Cpdfpage.iter_pages
      (fun pagenum page ->
         let pagenum = if real_pagenum > 0 then real_pagenum else pagenum in
         (* 1. Get all image names and their native resolutions from resources as string * int * int *)
         match Pdf.lookup_direct pdf "/XObject" page.Pdfpage.resources with
          | Some (Pdf.Dictionary xobjects) ->
              iter
                (function (name, xobject) ->
                   let objnum = match xobject with Pdf.Indirect i -> i | _ -> 0 in
                   match Pdf.lookup_direct pdf "/Subtype" xobject with
                   | Some (Pdf.Name "/Image") ->
                       let width =
                         match Pdf.lookup_direct pdf "/Width" xobject with
                         | Some x -> Pdf.getnum pdf x
                         | None -> 1.
                       and height =
                         match Pdf.lookup_direct pdf "/Height" xobject with
                         | Some x -> Pdf.getnum pdf x
                         | None -> 1.
                       in
                         images := (pagenum, name, Image (int_of_float width, int_of_float height), objnum)::!images
                   | Some (Pdf.Name "/Form") ->
                       let resources =
                         match Pdf.lookup_direct pdf "/Resources" xobject with
                         | None -> page.Pdfpage.resources (* Inherit from page or form above. *)
                         | Some r -> r
                       and contents =
                         xobject 
                       and matrix =
                         match Pdf.lookup_direct pdf "/Matrix" xobject with
                         | Some (Pdf.Array [a; b; c; d; e; f]) ->
                             {Pdftransform.a = Pdf.getnum pdf a; Pdftransform.b = Pdf.getnum pdf b; Pdftransform.c = Pdf.getnum pdf c;
                              Pdftransform.d = Pdf.getnum pdf d; Pdftransform.e = Pdf.getnum pdf e; Pdftransform.f = Pdf.getnum pdf f}
                         | _ -> Pdftransform.i_matrix
                       in
                         images := (pagenum, name, Form (matrix, contents, resources), objnum)::!images
                   | _ -> ()
                )
                xobjects
          | _ -> ())
      pdf
      (if real_pagenum = 0 then range else [1]);
      (* Now, split into differing pages, and call [image_resolution_page] on each one *)
      let pagesplits =
        map
          (function (a, _, _, _)::_ as ls -> (a, ls) | _ -> assert false)
          (collate (fun (a, _, _, _) (b, _, _, _) -> compare a b) (rev !images))
      and pages =
        Pdfpage.pages_of_pagetree pdf
      in
      (* If inline is set we in fact need to process all pages in the range
         even if no image xobjects are linked to that page. So, add
         fake entries with empty image lists. *)
      let pagesplits =
        let fsts = map fst pagesplits in
          if inline then
            option_map (fun p -> if mem p fsts then None else Some (p, [])) range @ pagesplits
          else
            pagesplits 
      in
        iter
          (function (pagenum, images) ->
             let pagenum = if real_pagenum > 0 then 1 else pagenum in
             let page = select pagenum pages in
               image_resolution_page ~inline pdf page pagenum images)
          pagesplits

let is_below_dpi dpi (_, _, _, _, wdpi, hdpi, _) =
  wdpi < dpi || hdpi < dpi

let image_resolution ~inline pdf range dpi =
  image_results := [];
  image_resolution ~inline pdf range 0;
  sort compare (rev (keep (is_below_dpi dpi) !image_results))

let image_resolution_json ~inline pdf range dpi =
  let images = image_resolution ~inline pdf range dpi in
    Pdfio.bytes_of_string
      (Cpdfyojson.Safe.pretty_to_string
        (`List (map (fun (pagenum, xobject, w, h, wdpi, hdpi, objnum) ->
           `Assoc [("Object", `Int objnum); ("Page", `Int pagenum); ("XObject", `String xobject);
                   ("W", `Int w); ("H", `Int h); ("Xdpi", `Float wdpi); ("Ydpi", `Float hdpi)]) images)))

(* All the images in file referenced at least once from the given range of pages. *)
let images ~inline pdf range =
  let images = null_hash () in
  let formnums = null_hash () in (* (page number, object number) of forms done *)
  let forminlines = null_hash () in (* inline images of each form, by object number *)
  let iifakeobjs = null_hash () in
  (* Make a fake object for each inline image *)
  let inline_images stream =
    if not inline then [] else
      begin
        let resources =
          match Pdf.lookup_direct pdf "/Resources" stream with
          | Some d -> d
          | None -> Pdf.Dictionary []
        in
        let contents =
          match Pdf.lookup_direct pdf "/Contents" stream with
          | Some (Pdf.Indirect i) -> [Pdf.Indirect i]
          | Some (Pdf.Array a) -> a
          | _ -> []
        in
          let ops = Pdfops.parse_operators pdf resources contents in
            option_map
              (function
               | Pdfops.InlineImage (dict, _, data) ->
                   let dict = Pdf.add_dict_entry dict "/Subtype" (Pdf.Name "/Image") in
                   let dict = Pdf.add_dict_entry dict "/Length" (Pdf.Integer (bytes_size data)) in
                   let i = Pdf.addobj pdf (Pdf.Stream {contents = dict, Pdf.Got data}) in
                     Hashtbl.add iifakeobjs i ();
                     Some (Pdf.Indirect i)
               | _ -> None)
              ops
      end
  in
  let rec process_inline_images pagenum xobjects =
    iter
      (fun xobject ->
         process_xobject (Pdf.Dictionary []) pagenum (Pdfpage.blankpage Pdfpaper.a4) ("/InlineImage", xobject))
      xobjects
  and process_xobject resources pagenum page (name, xobject) =
    match Pdf.lookup_direct pdf "/Subtype" xobject with
    | Some (Pdf.Name "/Image") ->
        begin match xobject with
        | Pdf.Indirect i ->
            begin match Hashtbl.find images i with
            | (pagenums, n, w, h, s, bpc, cs, f, mt) ->
                (* Pages are done one at a time, so this page can only be at the head. *)
                if hd pagenums <> pagenum then
                  begin
                    Hashtbl.replace images i (pagenum::pagenums, n, w, h, s, bpc, cs, f, mt);
                    (* Any mask is used on this page too. *)
                    match mt with
                    | (_, 0) -> ()
                    | (_, m) -> process_xobject resources pagenum page ("/SMask", Pdf.Indirect m)
                  end
            | exception Not_found ->
                let width =
                  match Pdf.lookup_direct_orelse pdf "/Width" "/W" xobject with
                  | Some x -> Pdf.getnum pdf x
                  | None -> 1.
                and height =
                  match Pdf.lookup_direct_orelse pdf "/Height" "/H" xobject with
                  | Some x -> Pdf.getnum pdf x
                  | None -> 1.
                and size =
                  match Pdf.lookup_direct pdf "/Length" xobject with
                  | Some (Pdf.Integer x) -> x
                  | _ -> 0
                and bpc =
                  match Pdf.lookup_direct_orelse pdf "/BitsPerComponent" "/BPC" xobject with
                  | Some (Pdf.Integer x) -> Some x
                  | _ -> None
                and colourspace =
                  match Pdf.lookup_direct_orelse pdf "/ColorSpace" "/CS" xobject with
                  | Some x -> Some (Pdfspace.string_of_colourspace (Pdfspace.read_colourspace pdf resources x))
                  | None -> None
                and filter =
                  match Pdf.lookup_direct_orelse pdf "/Filter" "/F" xobject with
                  | Some (Pdf.Array [Pdf.Name "/CCITTFaxDecode"] | Pdf.Name "/CCITTFaxDecode") ->
                      begin match Pdf.lookup_chain pdf xobject ["/DecodeParms"; "/K"] with
                      | Some (Pdf.Integer n) when n < 0 -> Some "/CCITTFaxDecodeG4"
                      | Some (Pdf.Integer n) when n > 0 -> Some "/CCITTFaxDecodeG32D"
                      | Some (Pdf.Integer 0) -> Some "/CCITTFaxDecodeG31D"
                      | _ ->
                          begin match Pdf.lookup_chain pdf xobject ["/DecodeParms"; "/[0]"; "/K"] with
                          | Some (Pdf.Integer n) when n < 0 -> Some "/CCITTFaxDecodeG4"
                          | Some (Pdf.Integer n) when n > 0 -> Some "/CCITTFaxDecodeG32D"
                          | Some (Pdf.Integer 0) -> Some "/CCITTFaxDecodeG31D"
                          | _ -> Some "/CCITTFaxDecode"
                          end
                      end
                  | Some (Pdf.Array [Pdf.Name "/JBIG2Decode"] | Pdf.Name "/JBIG2Decode") ->
                      begin match Pdf.lookup_chain pdf xobject ["/DecodeParms"; "/JBIG2Globals"], Pdf.lookup_chain pdf xobject ["/DecodeParms"; "/[0]"; "/JBIG2Globals"] with
                      | Some _, _ | _, Some _ -> Some "/JBIG2DecodeLossy"
                      | _ -> Some "/JBIG2DecodeLossless"
                      end
                  | Some (Pdf.Array [x]) | Some x ->
                      Some (Pdfwrite.string_of_pdf x)
                  | None -> None
                and masktype =
                  match Pdf.lookup_direct_orelse pdf "/ImageMask" "/IM" xobject with
                  | Some (Pdf.Boolean true) -> ("ImageMask", 0)
                  | _ ->
                      match Pdf.lookup_direct pdf "/Mask" xobject with
                      | Some (Pdf.Stream _) ->
                          let objnum =
                            match Pdf.direct pdf xobject with
                            | Pdf.Stream {contents = (Pdf.Dictionary d, _)} ->
                                begin match lookup "/Mask" d with
                                | Some (Pdf.Indirect i) ->
                                    process_xobject resources pagenum page ("/Mask", Pdf.Indirect i);
                                    i
                                | _ -> 0
                                end
                            | _ -> 0
                          in
                            ("ExplicitMask", objnum)
                      | Some _ -> ("ColourKeyMask", 0)
                      | None ->
                          match Pdf.lookup_direct pdf "/SMask" xobject with
                          | Some _ ->
                              let objnum =
                                match Pdf.direct pdf xobject with
                                | Pdf.Stream {contents = (Pdf.Dictionary d, _)} ->
                                    begin match lookup "/SMask" d with
                                    | Some (Pdf.Indirect i) ->
                                        process_xobject resources pagenum page ("/SMask", Pdf.Indirect i);
                                        i
                                    | _ -> 0
                                    end
                                | _ -> 0
                              in
                                ("SMask", objnum)
                          | _ ->
                              match Pdf.lookup_direct pdf "/SMaskInData" xobject with
                              | Some _ -> ("SMaskInData", 0)
                              | _ -> ("NoMask", 0)
                in
                  Hashtbl.replace images i ([pagenum], name, int_of_float width, int_of_float height, size, bpc, colourspace, filter, masktype)
            end
        | _ -> ()
        end
    | Some (Pdf.Name "/Form") ->
        begin match xobject with
        | Pdf.Indirect i ->
            if not (Hashtbl.mem formnums (pagenum, i)) then
              begin
                Hashtbl.add formnums (pagenum, i) ();
                let resources =
                  match Pdf.lookup_direct pdf "/Resources" xobject with Some d -> d | None -> Pdf.Dictionary []
                in
                let inlines =
                  match Hashtbl.find forminlines i with
                  | x -> x
                  | exception Not_found ->
                      let x = inline_images (Pdf.Dictionary [("/Resources", resources); ("/Contents", Pdf.Indirect i)]) in
                        Hashtbl.add forminlines i x;
                        x
                in
                  process_inline_images pagenum inlines;
                  process_resources pagenum page resources
              end
        | _ -> ()
        end
    | _ -> ()
  and process_resources pagenum page resources =
    begin match Pdf.lookup_direct pdf "/XObject" resources with
    | Some (Pdf.Dictionary xobjects) -> iter (process_xobject resources pagenum page) xobjects
    | _ -> ()
    end;
    iter (fun g -> process_xobject resources pagenum page ("/G", g)) (softmask_groups pdf resources)
    in
      Cpdfpage.iter_pages
        (fun pagenum page ->
          let fakeobj = Pdf.Dictionary [("/Resources", page.resources); ("/Contents", Pdf.Array page.content)] in
           process_inline_images pagenum (inline_images fakeobj);
           process_resources pagenum page page.Pdfpage.resources)
        pdf
        range;
        Hashtbl.iter (fun k _ -> Pdf.removeobj pdf k) iifakeobjs;
        let images = list_of_hashtbl images in
        let images = map (fun (i, (pnums, n, w, h, s, bpc, c, filter, mt)) -> (i, (setify (sort compare pnums), n, w, h, s, bpc, c, filter, mt))) images in
        let images = sort (fun (_, (pnums, _, _, _, _, _, _, _, _)) (_, (pnums', _, _, _, _, _, _, _, _)) -> compare (hd pnums) (hd pnums')) images in
         `List
           (map
             (fun (i, (pnums, n, w, h, size, bpc, cs, filter, (masktype, maskobjnum))) ->
               `Assoc [("Object", `Int (if Hashtbl.mem iifakeobjs i then 0 else i));
                       ("Pages", `List (map (fun x -> `Int x) pnums));
                       ("Name", `String n);
                       ("Width", `Int w);
                       ("Height", `Int h);
                       ("Bytes", `Int size);
                       ("BitsPerComponent", match bpc with None -> `Null | Some bpc -> `Int bpc);
                       ("Colourspace", match cs with None -> `Null | Some s -> `String s);
                       ("Filter", match filter with None -> `Null | Some s -> `String s);
                       ("Mask", `String masktype);
                       ("MaskObjNum", match maskobjnum with 0 -> `Null | n -> `Int n)])
             images)

let obj_of_jpeg_data data =
  let w, h, components = Cpdfjpeg.jpeg_info data in
  let colourspace, decode =
    match components with
    | 1 -> "/DeviceGray", []
    | 3 -> "/DeviceRGB", []
    | 4 ->
        (* PDF viewers don't undo Adobe's inversion of CMYK, so we must ask. *)
        "/DeviceCMYK",
        if Cpdfjpeg.jpeg_has_adobe_marker data then
          ["/Decode", Pdf.Array (map (fun x -> Pdf.Integer x) [1; 0; 1; 0; 1; 0; 1; 0])]
        else
          []
    | n -> error (Printf.sprintf "JPEG with %i colour components not supported" n)
  in
  let d = 
    ["/Length", Pdf.Integer (Pdfio.bytes_size data);
     "/Filter", Pdf.Name "/DCTDecode";
     "/BitsPerComponent", Pdf.Integer 8;
     "/ColorSpace", Pdf.Name colourspace;
     "/Subtype", Pdf.Name "/Image";
     "/Width", Pdf.Integer w;
     "/Height", Pdf.Integer h]
    @ decode
  in
    Pdf.Stream {contents = (Pdf.Dictionary d, Pdf.Got data)}, []

(* Given all the IDAT data, decompress and depredict, split the alpha channel
   off, and compress the colour and alpha data as two new streams. Samples are
   8 or 16 bit. *)
let split_mask png =
  let {Cpdfpng.width; height; bitdepth; colortype; idat} = png in
  let channels = match colortype with 4 -> 1 | 6 -> 3 | _ -> error "obj_of_png_data/split_mask: bad colortype" in
  if bitdepth <> 8 && bitdepth <> 16 then error "PNG has a bad bit depth" else
  let data = Pdfcodec.decode_predictor 15 (channels + 1) bitdepth width (Pdfcodec.decode_flate idat) in
  let alpha_bytes = bitdepth / 8 in
  let colour_bytes = channels * alpha_bytes in
  let pixel_bytes = colour_bytes + alpha_bytes in
  let pixels = min (width * height) (bytes_size data / pixel_bytes) in
  let colour = mkbytes (pixels * colour_bytes) in
  let alpha = mkbytes (pixels * alpha_bytes) in
    for p = 0 to pixels - 1 do
      for b = 0 to colour_bytes - 1 do
        bset colour (p * colour_bytes + b) (bget data (p * pixel_bytes + b))
      done;
      for b = 0 to alpha_bytes - 1 do
        bset alpha (p * alpha_bytes + b) (bget data (p * pixel_bytes + colour_bytes + b))
      done
    done;
    (Pdfcodec.encode_flate colour, Some (Pdfcodec.encode_flate alpha), false)

(* The colour space for a palette PNG, and the number of palette entries. *)
let palette_colourspace png =
  match png.Cpdfpng.palette with
  | Some p when bytes_size p > 0 && bytes_size p mod 3 = 0 && mem png.bitdepth [1; 2; 4; 8] ->
      let entries = min (bytes_size p / 3) (1 lsl png.bitdepth) in
        Pdf.Array
          [Pdf.Name "/Indexed"; Pdf.Name "/DeviceRGB"; Pdf.Integer (entries - 1);
           Pdf.String (String.sub (string_of_bytes p) 0 (entries * 3))]
  | _ -> error "PNG has a missing or bad palette"

(* If a palette PNG has any entries which are not opaque, look up each pixel
   to build 8 bit mask data. The image data itself is not altered. *)
let palette_mask png =
  match png.Cpdfpng.transparency with
  | None -> None
  | Some alphas ->
      let alpha = Array.init 256 (fun i -> if i < bytes_size alphas then bget alphas i else 255) in
      if Array.for_all (( = ) 255) alpha then None else
      let {Cpdfpng.width; height; bitdepth; idat} = png in
      let data = Pdfcodec.decode_predictor 15 1 bitdepth width (Pdfcodec.decode_flate idat) in
      let stride = (width * bitdepth + 7) / 8 in
      if bytes_size data < stride * height then error "PNG has too little image data" else
      let mask = mkbytes (width * height) in
        for y = 0 to height - 1 do
          for x = 0 to width - 1 do
            let bit = x * bitdepth in
            let byte = bget data (y * stride + bit / 8) in
            let index = (byte lsr (8 - bitdepth - bit mod 8)) land ((1 lsl bitdepth) - 1) in
              bset mask (y * width + x) alpha.(index)
          done
        done;
        Some (Pdfcodec.encode_flate mask)

(* A PNG without an alpha channel or palette may have a single transparent
   colour, given as a 16 bit number for each component. *)
let transparent_colour png =
  match png.Cpdfpng.transparency, png.colortype with
  | Some t, 0 when bytes_size t = 2 -> Some t
  | Some t, 2 when bytes_size t = 6 -> Some t
  | _ -> None

(* This is a colour key mask in PDF... *)
let colour_key_mask png =
  match transparent_colour png with
  | Some t when png.Cpdfpng.bitdepth < 16 ->
      let value n = (bget t (n * 2) * 256 + bget t (n * 2 + 1)) land ((1 lsl png.bitdepth) - 1) in
        ["/Mask", Pdf.Array (flatten (map (fun n -> let v = Pdf.Integer (value n) in [v; v]) (indx0 (many () (bytes_size t / 2)))))]
  | _ -> []

(* ...but Ghostscript and Poppler ignore those for 16 bit images, so then we
   build 8 bit mask data instead. *)
let transparent_colour_mask png =
  match transparent_colour png with
  | Some t when png.Cpdfpng.bitdepth = 16 ->
      let {Cpdfpng.width; height; idat} = png in
      let n = bytes_size t in
      let data = Pdfcodec.decode_predictor 15 (n / 2) 16 width (Pdfcodec.decode_flate idat) in
      if bytes_size data < width * height * n then error "PNG has too little image data" else
      let mask = mkbytes (width * height) in
        for p = 0 to width * height - 1 do
          let rec matches b = b = n || bget data (p * n + b) = bget t b && matches (b + 1) in
            bset mask p (if matches 0 then 0 else 255)
        done;
        Some (Pdfcodec.encode_flate mask)
  | _ -> None

(* Set importing when reading a user's PNG. When it is not set, palette PNGs,
   interlaced PNGs, and 16 bit PNGs with alpha are rejected, and any transparent
   colour is ignored. Image processing and redaction depend on
   this when reading back the output of external programs, because they retain
   the original colour space and bit depth. *)
let obj_of_png_data ~importing pdf data =
  let png = Cpdfpng.read_png ~importing (Pdfio.input_of_bytes data) in
  if not importing && png.bitdepth > 8 && mem png.colortype [4; 6] then error "Cannot use alpha PNGs with >8bpp" else
  let imagedata, mask, predictor =
    match png.colortype with
    | 4 | 6 -> split_mask png
    | _ -> png.idat, None, true
  in
  let mask, mask_bitdepth =
    match png.colortype with
    | 3 -> palette_mask png, 8
    | 0 | 2 when importing -> transparent_colour_mask png, 8
    | _ -> mask, png.bitdepth
  in
  let smask =
    match mask with
    | None -> []
    | Some data ->
        let smask =
          Pdf.Stream
           {contents = (Pdf.Dictionary
             ["/Length", Pdf.Integer (Pdfio.bytes_size data);
              "/Subtype", Pdf.Name "/Image";
              "/BitsPerComponent", Pdf.Integer mask_bitdepth;
              "/ColorSpace", Pdf.Name "/DeviceGray";
              "/Width", Pdf.Integer png.width;
              "/Height", Pdf.Integer png.height;
              "/Filter", Pdf.Name "/FlateDecode"],
             Pdf.Got data)}
        in
          ["/SMask", Pdf.Indirect (Pdf.addobj pdf smask)]
  in
  let d =
    ["/Length", Pdf.Integer (Pdfio.bytes_size imagedata);
     "/Subtype", Pdf.Name "/Image";
     "/BitsPerComponent", Pdf.Integer png.bitdepth;
     "/ColorSpace", (match png.colortype with 0 | 4 -> Pdf.Name "/DeviceGray" | 2 | 6 -> Pdf.Name "/DeviceRGB" | 3 -> palette_colourspace png | _ -> error "obj_of_png_data unknown colortype");
     "/Width", Pdf.Integer png.width;
     "/Height", Pdf.Integer png.height;
     "/Filter", Pdf.Name "/FlateDecode"]
    @
     (if predictor then
       ["/DecodeParms", Pdf.Dictionary
          ["/BitsPerComponent", Pdf.Integer png.bitdepth;
           "/Colors", Pdf.Integer (match png.colortype with 0 | 3 | 4 -> 1 | 2 | 6 -> 3 | _ -> error "obj_of_png_data unknown colortype ");
           "/Columns", Pdf.Integer png.width;
           "/Predictor", Pdf.Integer 15]]
      else
        [])
     @ smask
     @ (if importing then colour_key_mask png else [])
  in
    Pdf.Stream {contents = (Pdf.Dictionary d, Pdf.Got imagedata)}, []

let obj_of_jpeg2000_data data =
  let w, h = Cpdfjpeg2000.jpeg2000_dimensions data in
  let d =
    ["/Length", Pdf.Integer (Pdfio.bytes_size data);
     "/Filter", Pdf.Name "/JPXDecode";
     "/Subtype", Pdf.Name "/Image";
     "/Width", Pdf.Integer w;
     "/Height", Pdf.Integer h]
  in
    Pdf.Stream {contents = (Pdf.Dictionary d, Pdf.Got data)}, [] 

(* Return the width, height, and horizontal and vertical resolution in pixels per
   metre (zero if unknown) of a JBIG2 image in the embedded organisation
   used in PDF, that is to say a list of segments with no file header. We walk
   the segments to find the page information segment, which need not be first.
   If the height there is unknown, we use the last of the end of stripe
   segments. *)
let jbig2_info data =
  let size = bytes_size data in
  let get i = if i >= size then error "JBIG2 dimensions not found: data ends early" else bget data i in
  let get16 i = get i * 256 + get (i + 1) in
  let get32 i = get16 i * 65536 + get16 (i + 2) in
  let unknown = 0xFFFFFFFF in
  (* Read a segment header, giving type, data position, and position of next segment. *)
  let read_segment i =
    let number = get32 i in
    let flags = get (i + 4) in
    let typ = flags land 0x3F in
    let referred, i =
      match get (i + 5) lsr 5 with
      | 7 -> let n = get32 (i + 5) land 0x1FFFFFFF in n, i + 9 + (n + 8) / 8
      | n -> n, i + 6
    in
    let i = i + referred * (if number <= 256 then 1 else if number <= 65536 then 2 else 4) in
    let i = i + (if flags land 0x40 > 0 then 4 else 1) in
    let length = get32 i in
    let start = i + 4 in
      if length <> unknown then (typ, start, start + length) else
        (* Only allowed for an immediate generic region. The data ends with a
           two byte sequence, depending on the coding, and a four byte row count. *)
        if typ <> 38 then error "JBIG2 dimensions not found: bad segment length" else
        let a, b = if get (start + 17) land 1 > 0 then 0x00, 0x00 else 0xFF, 0xAC in
        let rec find_end i = if get i = a && get (i + 1) = b then i + 6 else find_end (i + 1) in
          (typ, start, find_end (start + 18))
  in
  let rec height_from_stripes h i =
    if i + 11 > size then h else
      match read_segment i with
      | 49, _, _ -> h (* End of page *)
      | 50, start, next -> height_from_stripes (get32 start + 1) next
      | _, _, next -> height_from_stripes h next
  in
  let rec find_page i =
    if i + 11 > size then error "JBIG2 dimensions not found: no page information segment" else
      match read_segment i with
      | 48, start, next ->
          let h = get32 (start + 4) in
            (get32 start, (if h = unknown then height_from_stripes 0 next else h), get32 (start + 8), get32 (start + 12))
      | _, _, next -> find_page next
  in
    if size >= 8 && get32 0 = 0x974A4232 && get32 4 = 0x0D0A1A0A then
      error "JBIG2 file has a file header, so cannot be used in a PDF. With jbig2enc, use -p."
    else
      match find_page 0 with
      | (w, h, _, _) when w <= 0 || h <= 0 -> error "JBIG2 has zero or unknown width or height"
      | info -> info

let jbig2_resolution data =
  match jbig2_info data with
  | _, _, x, y -> Some (float_of_int x *. 0.0254, float_of_int y *. 0.0254)
  | exception _ -> None

let obj_of_jbig2_data ?global data =
  let d, extra =
    let decodeparms, extra =
      match global with
      | Some data ->
          [("/DecodeParms", Pdf.Dictionary [("/JBIG2Globals", Pdf.Indirect 10000)])],
          [(10000, Pdf.Stream {contents = (Pdf.Dictionary [("/Length", Pdf.Integer (bytes_size data))], Pdf.Got data)})]
      | None ->
          [], []
    in
    let w, h, _, _ = jbig2_info data in
      [("/Length", Pdf.Integer (Pdfio.bytes_size data));
       ("/Filter", Pdf.Name "/JBIG2Decode");
       ("/Subtype", Pdf.Name "/Image");
       ("/BitsPerComponent", Pdf.Integer 1);
       ("/ColorSpace", Pdf.Name "/DeviceGray");
       ("/Width", Pdf.Integer w);
       ("/Height", Pdf.Integer h)]
      @ decodeparms, extra
  in
    Pdf.Stream {contents = (Pdf.Dictionary d, Pdf.Got data)}, extra

(* The matrix to draw an image upright on a page of the given size, given its
   Exif orientation. Orientations 5 to 8 exchange width and height. *)
let matrix_of_orientation orientation w h =
  let a, b, c, d, e, f =
    match orientation with
    | 2 -> -.w, 0., 0., h, w, 0. (* Mirrored left to right *)
    | 3 -> -.w, 0., 0., -.h, w, h (* Upside down *)
    | 4 -> w, 0., 0., -.h, 0., h (* Mirrored top to bottom *)
    | 5 -> 0., -.h, -.w, 0., w, h (* Mirrored in the top-left to bottom-right diagonal *)
    | 6 -> 0., -.h, w, 0., 0., h (* Needs turning clockwise *)
    | 7 -> 0., h, w, 0., 0., 0. (* Mirrored in the other diagonal *)
    | 8 -> 0., h, -.w, 0., w, 0. (* Needs turning anticlockwise *)
    | _ -> w, 0., 0., h, 0., 0.
  in
    {Pdftransform.a; b; c; d; e; f}

type dpi =
  | AutoDPI
  | DPI of float

(* The page size in points for an image of the given size in pixels. Resolutions
   in files may be absent or nonsense, so we ignore any which are not usable, or
   would give a page outside Acrobat's traditional limits. *)
let page_size_of_image dpi file_resolution data w h =
  let size (x, y) = (w *. 72. /. x, h *. 72. /. y) in
  let suitable (w, h) = w >= 3. && h >= 3. && w <= 14400. && h <= 14400. in
  (* Resolutions stored as a whole number of pixels per metre are not exact. *)
  let tidy x = let r = Float.round x in if abs_float (x -. r) < 0.013 then r else x in
    match dpi with
    | None -> (w, h)
    | Some (DPI x) ->
        if suitable (size (x, x)) then size (x, x) else
          error (Printf.sprintf "-dpi %g would give a page smaller than 3 points or larger than 14400 points" x)
    | Some AutoDPI ->
        match file_resolution data with
        | Some (x, y) when x > 0. && y > 0. && suitable (size (tidy x, tidy y)) -> size (tidy x, tidy y)
        | _ -> (w, h)

let image_of_input ?subformat ?title ?(orientation = fun _ -> 1) ?dpi ?(file_resolution = fun _ -> None) ~process_struct_tree fobj i =
  let pdf, title =
    match subformat with
    | None -> Pdf.empty (), begin match title with Some x -> x | None -> "" end
    | Some Cpdfua.PDFUA1 ->
        begin match title with
        | None -> error "no -title given" 
        | Some title -> Cpdfua.create_pdfua1 title Pdfpaper.a4 1, title
        end
    | Some Cpdfua.PDFUA2 ->
        begin match title with
        | None -> error "no -title given"
        | Some title -> Cpdfua.create_pdfua2 title Pdfpaper.a4 1, title
        end
  in
  let data = Pdfio.bytes_of_input i 0 i.Pdfio.in_channel_length in
  let obj, extras = fobj pdf data in
  iter (Pdf.addobj_given_num pdf) extras;
  let w = match Pdf.lookup_direct pdf "/Width" obj with Some x -> Pdf.getnum pdf x | _ -> assert false in
  let h = match Pdf.lookup_direct pdf "/Height" obj with Some x -> Pdf.getnum pdf x | _ -> assert false in
  let w, h = page_size_of_image dpi file_resolution data w h in
  let orientation = orientation data in
  let w, h = if orientation >= 5 then h, w else w, h in
  let structinfo =
    match process_struct_tree, subformat with
    | _, (Some Cpdfua.PDFUA1 | Some Cpdfua.PDFUA2) | true, _ -> true
    | _ -> false
  in
    if subformat = Some Cpdfua.PDFUA2 then
      begin
        let str = Pdf.addobj pdf Pdf.Null in
        let figure = Pdf.addobj pdf Pdf.Null in
        let parent_tree = Pdf.addobj pdf Pdf.Null in
        let namespace = Pdf.addobj pdf (Pdf.Dictionary [("/NS", Pdf.String "http://iso.org/pdf2/ssn")]) in
        let document = Pdf.addobj pdf Pdf.Null in
        Pdf.addobj_given_num pdf (document, Pdf.Dictionary [("/K", Pdf.Array [Pdf.Indirect figure]); ("/P", Pdf.Indirect str); ("/S", Pdf.Name "/Document"); ("/NS", Pdf.Indirect namespace)]);
        Pdf.addobj_given_num pdf (parent_tree, Pdf.Dictionary [("/Nums", Pdf.Array [Pdf.Integer 1; Pdf.Array [Pdf.Indirect figure]])]);
        Pdf.addobj_given_num pdf (figure, Pdf.Dictionary [("/K", Pdf.Array [Pdf.Integer 0]); ("/P", Pdf.Indirect document); ("/S", Pdf.Name "/Figure"); ("/Alt", Pdf.String title)]);
        Pdf.addobj_given_num pdf (str, Pdf.Dictionary [("/Namespaces", Pdf.Array [Pdf.Indirect namespace]); ("/Type", Pdf.Name "/StructTreeRoot");
                                                       ("/K", Pdf.Array [Pdf.Indirect document]); ("/ParentTree", Pdf.Indirect parent_tree)]);
        Pdf.replace_chain pdf ["/Root"; "/StructTreeRoot"] (Pdf.Indirect str)
      end
    else if process_struct_tree || subformat = Some Cpdfua.PDFUA1 then
      begin
        let str = Pdf.addobj pdf Pdf.Null in
        let figure = Pdf.addobj pdf Pdf.Null in
        let parent_tree = Pdf.addobj pdf Pdf.Null in
        Pdf.addobj_given_num pdf (parent_tree, Pdf.Dictionary [("/Nums", Pdf.Array [Pdf.Integer 1; Pdf.Array [Pdf.Indirect figure]])]);
        Pdf.addobj_given_num pdf (figure, Pdf.Dictionary [("/K", Pdf.Array [Pdf.Integer 0]); ("/P", Pdf.Indirect str); ("/S", Pdf.Name "/Figure"); ("/Alt", Pdf.String title)]);
        Pdf.addobj_given_num pdf (str, Pdf.Dictionary [("/Type", Pdf.Name "/StructTreeRoot"); ("/K", Pdf.Array [Pdf.Indirect figure]); ("/ParentTree", Pdf.Indirect parent_tree)]);
        Pdf.replace_chain pdf ["/Root"; "/StructTreeRoot"] (Pdf.Indirect str)
      end;
  let ops =
      (if structinfo then [Pdfops.Op_BDC ("/Figure", Pdf.Dictionary [("/MCID", Pdf.Integer 0)])] else [])
    @ [Pdfops.Op_cm (matrix_of_orientation orientation w h);
       Pdfops.Op_Do "/I0"]
    @ (if structinfo then [Pdfops.Op_EMC] else [])
  in
  let page =
    {Pdfpage.content = [Pdfops.stream_of_ops ops];
     Pdfpage.mediabox = Pdf.Array [Pdf.Real 0.; Pdf.Real 0.; Pdf.Real w; Pdf.Real h];
     Pdfpage.resources = Pdf.Dictionary ["/XObject", Pdf.Dictionary ["/I0", Pdf.Indirect (Pdf.addobj pdf obj)]];
     Pdfpage.rotate = Pdfpage.Rotate0;
     Pdfpage.rest = if structinfo then Pdf.Dictionary [("/StructParents", Pdf.Integer 1)] else Pdf.Dictionary []}
  in
  let pdf, pageroot = Pdfpage.add_pagetree [page] pdf in
    Pdfpage.add_root pageroot [] pdf

let suitable_num pdf dict =
  match Pdf.lookup_direct pdf "/ColorSpace" dict with
  | Some (Pdf.Name ("/DeviceRGB" | "/CalRGB")) -> 3
  | Some (Pdf.Name ("/DeviceGray" | "/CalGray")) -> 1
  | Some (Pdf.Name "/DeviceCMYK") -> 4
  | Some (Pdf.Array [Pdf.Name "/Lab"; _]) -> 3
  | Some (Pdf.Array [Pdf.Name "/ICCBased"; stream]) ->
      begin match Pdf.lookup_direct pdf "/N" stream with
      | Some (Pdf.Integer 3) -> 3
      | Some (Pdf.Integer 1) -> 1
      | Some (Pdf.Integer 4) -> 4
      | _ -> 0
      end
  | Some (Pdf.Array (Pdf.Name ("/Separation")::_)) -> ~-1
  | Some (Pdf.Array (Pdf.Name ("/Indexed")::_)) -> ~-2
  | _ -> 0

let jpeg_to_jpeg pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~interpolate ~q ~path_to_convert s dict reference =
  if q < 0. || q > 100. then error "Out of range quality. Must be 0..100";
  complain_convert path_to_convert;
  let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  if w * h < pixel_threshold then (if !debug_image_processing then msgf "pixel threshold not met\n%!"; None) else
  begin
  Pdf.getstream s;
  let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
  if size < length_threshold then (if !debug_image_processing then msgf "length threshold not met\n%!"; None) else
  let out = Filename.temp_file "cpdf" "convertin.jpg" in
  let out2 = Filename.temp_file "cpdf" "convertout.jpg" in
  let components = suitable_num pdf dict in
  let fh = open_out_bin out in
    begin match s with Pdf.Stream {contents = _, Pdf.Got d} -> Pdfio.bytes_to_output_channel fh d | _ -> () end;
    close_out fh;
    let command =
    let scaling =
      if jpeg_to_jpeg_scale <> 100. then
        [(if interpolate then "-sample" else "-resize"); string_of_float jpeg_to_jpeg_scale ^ "%"]
      else
        []
    in
      let command = 
        Filename.quote_command path_to_convert ([out] @ scaling @ ["-quality"; string_of_float q ^ "%"] @
        (if components = 3 then ["-define"; "colorspace:auto-grayscale=false"; "-type"; "truecolor"] else [])
        @ [out2])
      in
        command
    in
    job command ~temps:[out; out2] (fun retcode ->
    if retcode = 0 then
      begin
        try
          let result = open_in_bin out2 in
          let newsize = in_channel_length result in
          let perc_ok = float newsize /. float size < percentage_threshold /. 100. in
          if newsize < size && perc_ok || force then
            begin
              let data = Pdfio.bytes_of_input_channel result in
              let w, h = try Cpdfjpeg.jpeg_dimensions data with e -> (-1, -1) in
              if (w, h) = (-1, -1) then
                msgf "Could not determine JPEG dimensions. Skipping.\n%!"
              else
                begin
                  if !debug_image_processing then msgf "JPEG to JPEG %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
                  reference :=
                    Pdf.add_dict_entry (Pdf.add_dict_entry (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize)) "/Width" (Pdf.Integer w)) "/Height" (Pdf.Integer h),
                    Pdf.Got data
                end
            end
          else
           begin
             if !debug_image_processing then msgf "no size reduction\n%!"
           end;
          close_in result
       with e ->
         if !debug_image_processing then msgf "Error %S\n%!" (Printexc.to_string e);
         remove out;
         remove out2
      end
    else
      if !debug_image_processing then msgf "external process failed\n%!";
    remove out;
    remove out2)
  end

let jpeg2000_to_jpeg2000 pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~interpolate ~q ~path_to_convert s dict reference =
  if q < 0. || q > 100. then error "Out of range quality. Must be 0..100";
  complain_convert path_to_convert;
  let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  if w * h < pixel_threshold then (if !debug_image_processing then msgf "pixel threshold not met\n%!"; None) else
  begin
  Pdf.getstream s;
  let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
  if size < length_threshold then (if !debug_image_processing then msgf "length threshold not met\n%!"; None) else
  let out = Filename.temp_file "cpdf" "convertin.jp2" in
  let out2 = Filename.temp_file "cpdf" "convertout.jp2" in
  let fh = open_out_bin out in
    begin match s with Pdf.Stream {contents = _, Pdf.Got d} -> Pdfio.bytes_to_output_channel fh d | _ -> () end;
    close_out fh;
    let command =
    let scaling =
      if jpeg_to_jpeg_scale <> 100. then
        [(if interpolate then "-sample" else "-resize"); string_of_float jpeg_to_jpeg_scale ^ "%"]
      else
        []
    in
      let command = 
        Filename.quote_command path_to_convert ([out] @ scaling @ ["-quality"; string_of_float q ^ "%"; out2])
      in
        command
    in
    job command ~temps:[out; out2] (fun retcode ->
    if retcode = 0 then
      begin
        try
          let result = open_in_bin out2 in
          let newsize = in_channel_length result in
          let perc_ok = float newsize /. float size < percentage_threshold /. 100. in
          if newsize < size && perc_ok || force then
            begin
              let data = Pdfio.bytes_of_input_channel result in
              let w, h = try Cpdfjpeg2000.jpeg2000_dimensions data with e -> (-1, -1) in
              if (w, h) = (-1, -1) then
                msgf "Could not determine JPEG2000 dimensions. Skipping.\n%!"
              else
                begin
                  if !debug_image_processing then msgf "JPEG2000 to JPEG2000 %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
                  reference :=
                    Pdf.add_dict_entry (Pdf.add_dict_entry (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize)) "/Width" (Pdf.Integer w)) "/Height" (Pdf.Integer h),
                    Pdf.Got data
                end
            end
          else
           begin
             if !debug_image_processing then msgf "no size reduction\n%!"
           end;
          close_in result
       with e ->
         if !debug_image_processing then msgf "Error %S\n%!" (Printexc.to_string e);
         remove out;
         remove out2
      end
    else
      if !debug_image_processing then msgf "external process failed\n%!";
    remove out;
    remove out2)
  end

let lossless_out pdf ~invert_cmyk ~pixel_threshold ~length_threshold extension s dict reference =
  let old = !reference in
  let restore () = reference := old in
  let bpc = Pdf.lookup_direct pdf "/BitsPerComponent" dict in
  let components = suitable_num pdf dict in
  match components, bpc with
  | (1 | 3 | 4 | -1 | -2), Some (Pdf.Integer (8 as bpc))
  | -2, Some (Pdf.Integer (4 as bpc)) ->
      let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
      let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
      if w * h < pixel_threshold then (if !debug_image_processing then msgf "pixel threshold not met\n%!"; None) else
      let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
      if size < length_threshold then (if !debug_image_processing then msgf "length threshold not met\n%!"; None) else
      begin
        Pdfcodec.decode_pdfstream_until_unknown pdf s;
        match Pdf.lookup_direct pdf "/Filter" (fst !reference) with Some x -> restore (); if !debug_image_processing then msgf "%S Unable to decompress\n%!" (Pdfwrite.string_of_pdf x); None | None ->
        let out = Filename.temp_file "cpdf" ("convertin" ^ (if suitable_num pdf dict < 4 then ".pnm" else ".cmyk")) in
        let out2 = Filename.temp_file "cpdf" ("convertout" ^ (if extension <> ".png" then extension else if suitable_num pdf dict < 4 then extension else ".cmyk")) in
        let fh = open_out_bin out in
        let data = match s with Pdf.Stream {contents = _, Pdf.Got d} -> d | _ -> assert false in
        (if bpc = 4 && components = -2 then pnm_to_channel_4bpp else
         if components = 3 then pnm_to_channel_24 else
         if components = 4 then (if invert_cmyk then cmyk_to_channel_32_invert else cmyk_to_channel_32) else pnm_to_channel_8) fh w h data;
        close_out fh;
        Some (out, out2, size, components, w, h)
      end
  | colspace, bpc ->
    let colspace = Pdf.lookup_direct pdf "/ColorSpace" dict in
    let colspace, bpc, filter = 
      (match colspace with None -> "none" | Some x -> Pdfwrite.string_of_pdf x),
      (match bpc with None -> "none" | Some x -> Pdfwrite.string_of_pdf x),
      (match Pdf.lookup_direct pdf "/Filter" dict with None -> "none" | Some x -> Pdfwrite.string_of_pdf x)
    in
      msg (Pdfwrite.string_of_pdf dict);
      msg (Printf.sprintf "%s (%s) [%s]\n" colspace bpc filter);
      if !debug_image_processing then msgf "colourspace not suitable\n%!";
      restore ();
      None (* an image we cannot or do not handle *)

let lossless_to_jpeg pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~qlossless ~path_to_convert s dict reference =
  complain_convert path_to_convert;
  match lossless_out pdf ~invert_cmyk:true ~pixel_threshold ~length_threshold ".jpg" s dict reference with
  | None -> None
  | Some (out, out2, _, -2, _, _) ->
      remove out;
      remove out2;
      if !debug_image_processing then msgf "skipping indexed colorspace\n%!";
      None
  | Some (out, out2, size, components, w, h) ->
  let command =
      (Filename.quote_command path_to_convert
        ((if components = 4 then ["-depth"; "8"; "-size"; string_of_int w ^ "x" ^ string_of_int h] else []) @
        [out; "-quality"; string_of_float qlossless ^ "%"] @
        (if components = 1 then ["-colorspace"; "Gray"] else if components = 4 then ["-colorspace"; "CMYK"] else ["-type"; "truecolor"]) @
        [out2]))
  in
  job command ~temps:[out; out2] (fun retcode ->
  if retcode = 0 then
    begin
      try
        let result = open_in_bin out2 in
        let newsize = in_channel_length result in
        let perc_ok = float newsize /. float size < percentage_threshold /. 100. in
        if newsize < size && perc_ok || force then
          begin
            if !debug_image_processing then msgf "lossless to JPEG %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
            reference :=
              (Pdf.add_dict_entry
                (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                 "/Filter"
                 (Pdf.Name "/DCTDecode")),
              Pdf.Got (Pdfio.bytes_of_input_channel result)
          end
        else
          begin
            if !debug_image_processing then msgf "no size reduction\n%!"
          end;
          close_in result
      with
        e ->
          if !debug_image_processing then msgf "Failed with %S\n%!" (Printexc.to_string e);
          remove out;
          remove out2
    end
  else
    if !debug_image_processing then msgf "Return code not zero\n%!";
  remove out;
  remove out2)

let test_components pdf dict =
  match suitable_num pdf dict with -1 | -2 -> 1 | x -> x 

let test_bpc pdf dict =
  match Pdf.lookup_direct pdf "/BitsPerComponent" dict with
  | Some (Pdf.Integer i) -> i
  | _ -> 0

(* Read dimensions output from imagemagick's info: "%w %h"*)
let read_info_dimensions filename =
  match Pdfgenlex.lex (Pdfio.input_of_string (contents_of_file filename)) with
  | [LexInt w; LexInt h] -> (w, h)
  | _ -> error "read_info_dimensions"

let lossless_resample pdf ~force ~pixel_threshold ~length_threshold ~factor ~interpolate ~path_to_convert s dict reference =
  complain_convert path_to_convert;
  let in_components = test_components pdf dict in
  let in_bpc = test_bpc pdf dict in
  (*msgf "***lossless_resample IN dictionary: %S\n" (Pdfwrite.string_of_pdf dict); *)
  (*msgf "\n***IN components = %i, bpc = %i\n" in_components in_bpc;*)
  match lossless_out pdf ~invert_cmyk:false ~pixel_threshold ~length_threshold ".png" s dict reference with
  | None -> None
  | Some (out, out2, size, components, w, h) ->
  let out3 = Filename.temp_file "cpdf" "dimens" in
  let command =
      (Filename.quote_command path_to_convert
        ((if components = 4 then ["-depth"; "8"; "-size"; string_of_int w ^ "x" ^ string_of_int h] else []) @ [out] @
        (if components = 1 then ["-define"; "png:color-type=0"; "-colorspace"; "Gray"]
         else if components = 3 then ["-define"; "png:color-type=2"; "-colorspace"; "sRGB"]
         else if components = 4 then ["-colorspace"; "CMYK"] else []) @
        [if interpolate && components > -2 then "-resize" else "-sample"; string_of_float factor ^ "%"] @ (if components = 4 then ["-write"] else []) @ [out2] @
        (if components = 4 then ["-format"; "%w %h"; "info:"] else [])))
      ^
        (if components = 4 then " >" ^ out3 else "") (* Quoting would mangle redirection. *)
  in
  job command ~temps:[out; out2; out3] (fun retcode ->
  try
  if retcode = 0 then
    begin
      let result = open_in_bin out2 in
      let newsize = in_channel_length result in
      if newsize < size || force then
        begin
          match rev (explode out2) with
          | 'k'::'y'::'m'::'c'::_ ->
            (* We have '.cmyk' not '.png' returned. *)
            let new_w, new_h = read_info_dimensions out3 in
            let dict =
              Pdf.remove_dict_entry
                (Pdf.remove_dict_entry
                  (Pdf.add_dict_entry
                    (Pdf.add_dict_entry dict "/Height" (Pdf.Integer new_h))
                    "/Width" (Pdf.Integer new_w))
                  "/DecodeParms")
                "/Filter"
            in
            if !debug_image_processing then msgf "lossless resample %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
            reference := (dict, Pdf.Got (Pdfio.bytes_of_input_channel result))
          | _ -> 
            reference :=
              (match fst (obj_of_png_data ~importing:false pdf (Pdfio.bytes_of_input_channel result)) with
              | Pdf.Stream {contents = Pdf.Dictionary d, data} as s ->
                  let out_components = test_components pdf s in
                  let out_bpc = test_bpc pdf s in
                  (*msgf "***OUT components = %i, bpc = %i\n" out_components out_bpc;*)
                  let rgb_to_grey_special =
                    let was_rgb =
                      match Pdf.lookup_direct pdf "/ColorSpace" dict with
                      | Some (Pdf.Name ("/DeviceRGB" | "/CalRGB")) -> true
                      | _ -> false
                    in
                      in_bpc = out_bpc && in_components = 3 && out_components = 1 && was_rgb
                  in
                  (*msgf "***rgb_to_grey_special = %b\n" rgb_to_grey_special;*)
                  if (out_components <> in_components || in_bpc <> out_bpc) && not rgb_to_grey_special then
                    begin
                      if !debug_image_processing then msgf "wrong bpc / components returned. Skipping.\n%!";
                      !reference
                    end
                  else
                  begin
                    if !debug_image_processing then msgf "lossless resample %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
                    let d' = fold_right (fun (k, v) d -> if k <> "/ColorSpace" || rgb_to_grey_special then add k v d else d) d (match dict with Pdf.Dictionary x -> x | _ -> []) in
                      (*msgf "***lossless_resample OUT dictionary: %S\n" (Pdfwrite.string_of_pdf (Pdf.Dictionary d')); *)
                      (Pdf.Dictionary d', data)
                  end
              | _ -> assert false)
        end
      else
        begin
          if !debug_image_processing then msgf "no size reduction\n%!"
        end;
        close_in result
    end;
    remove out;
    remove out2;
    remove out3
  with e ->
    if !debug_image_processing then msgf "Unable: %S\n" (Printexc.to_string e);
    remove out;
    remove out2;
    remove out3)

let lossless_resample_target_dpi objnum pdf ~force ~pixel_threshold ~length_threshold ~factor ~target_dpi_info ~interpolate ~path_to_convert s dict reference =
  try
    let real_factor = factor /. Hashtbl.find target_dpi_info objnum *. 100.  in
      if real_factor < 100. then
        lossless_resample pdf ~force ~pixel_threshold ~length_threshold ~factor:real_factor ~interpolate ~path_to_convert s dict reference
      else
        begin
          if !debug_image_processing then msgf "failed to meet dpi target\n%!";
          None
        end
  with
    Not_found -> if !debug_image_processing then msgf "Warning: orphaned image, skipping\n"; None (* Could not find DPI data - an orphan image. *)

let jpeg_to_jpeg_wrapper objnum pdf ~force ~target_dpi_info ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~jpeg_to_jpeg_dpi ~interpolate ~q ~path_to_convert s dict reference =
  if jpeg_to_jpeg_dpi = 0. then
    jpeg_to_jpeg pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~interpolate ~q ~path_to_convert s dict reference
  else
    try
      let factor = jpeg_to_jpeg_dpi in
      let real_factor = factor /. Hashtbl.find target_dpi_info objnum *. 100. in
        if real_factor < 100. then
          jpeg_to_jpeg pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale:real_factor ~interpolate ~q ~path_to_convert s dict reference
        else
          begin
            if !debug_image_processing then msgf "failed to meet dpi target\n%!";
            None
          end
    with
      Not_found -> if !debug_image_processing then msgf "Warning: orphaned image, skipping\n"; None (* Could not find DPI data - an orphan image. *)

let jpeg2000_to_jpeg2000_wrapper objnum pdf ~force ~target_dpi_info ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~jpeg_to_jpeg_dpi ~interpolate ~q ~path_to_convert s dict reference =
  if jpeg_to_jpeg_dpi = 0. then
    jpeg2000_to_jpeg2000 pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~interpolate ~q ~path_to_convert s dict reference
  else
    try
      let factor = jpeg_to_jpeg_dpi in
      let real_factor = factor /. Hashtbl.find target_dpi_info objnum *. 100. in
        if real_factor < 100. then
          jpeg2000_to_jpeg2000 pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale:real_factor ~interpolate ~q ~path_to_convert s dict reference
        else
          begin
            if !debug_image_processing then msgf "failed to meet dpi target\n%!";
            None
          end
    with
      Not_found -> if !debug_image_processing then msgf "Warning: orphaned image, skipping\n"; None (* Could not find DPI data - an orphan image. *)


let recompress_1bpp_ccitt_lossless ?jbig2dec ~force ~pixel_threshold ~length_threshold pdf s dict reference =
  let old = !reference in
  let restore () = reference := old in
  let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  if w * h < pixel_threshold then (if !debug_image_processing then msgf "pixel threshold not met\n%!") else
  let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
  if size < length_threshold then (if !debug_image_processing then msgf "length threshold not met\n%!") else
    begin
      Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf s;
      match Pdf.lookup_direct pdf "/Filter" (fst !reference) with
      | Some x ->
          if !debug_image_processing then msgf "could not decode - skipping %s length %i\n%!" (Pdfwrite.string_of_pdf x) size;
          restore ()
      | None ->
        let data = match s with Pdf.Stream {contents = _, Pdf.Got d} -> d | _ -> assert false in
        let compressed = Pdfcodec.encode_ccitt w h data in
        let newsize = bytes_size compressed in
          if newsize < size || force then
            begin
              if !debug_image_processing then msgf "1bpp to CCITT %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
              reference :=
                (Pdf.add_dict_entry
                (Pdf.add_dict_entry
                  (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                   "/Filter"
                   (Pdf.Array [Pdf.Name "/CCITTFaxDecode"])) "/DecodeParms" (Pdf.Array [Pdf.Dictionary [("/K", Pdf.Integer 0); ("/Columns", Pdf.Integer w)]])),
                Pdf.Got (compressed)
            end
           else
             if !debug_image_processing then msgf "no size reduction\n%!"
    end

let recompress_1bpp_ccittg4_lossless ?jbig2dec ~force ~pixel_threshold ~length_threshold pdf s dict reference =
  let old = !reference in
  let restore () = reference := old in
  let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  (*if w <> 25 || h <> 6 then (if !debug_image_processing then msgf "Debug skipping...\n%!") else*)
  if w * h < pixel_threshold then (if !debug_image_processing then msgf "pixel threshold not met\n%!") else
  let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
  if size < length_threshold then (if !debug_image_processing then msgf "length threshold not met\n%!") else
    begin
      Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf s;
      match Pdf.lookup_direct pdf "/Filter" (fst !reference) with
      | Some x ->
          if !debug_image_processing then msgf "could not decode - skipping %s length %i\n%!" (Pdfwrite.string_of_pdf x) size;
          restore ()
      | None ->
        let data = match s with Pdf.Stream {contents = _, Pdf.Got d} -> d | _ -> assert false in
        let compressed = Pdfcodec.encode_ccittg4 w h data in
        let newsize = bytes_size compressed in
          if newsize < size || force then
            begin
              if !debug_image_processing then msgf "1bpp to CCITT G4 %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
              reference :=
                (Pdf.add_dict_entry
                (Pdf.add_dict_entry
                  (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                   "/Filter"
                   (Pdf.Array [Pdf.Name "/CCITTFaxDecode"])) "/DecodeParms" (Pdf.Array [Pdf.Dictionary [("/K", Pdf.Integer ~-1); ("/Columns", Pdf.Integer w)]])),
                Pdf.Got (compressed)
            end
           else
             if !debug_image_processing then msgf "no size reduction\n%!"
    end

let recompress_1bpp_jbig2_lossless_job ?jbig2dec ~force ~pixel_threshold ~length_threshold ~path_to_jbig2enc pdf s dict reference =
  (* Small bug: if the lossless comes out larger than the lossy, and force is not in use, restore () will not restore the previous encoding: it will end up flated when the PDF is written. *)
  complain_jbig2enc path_to_jbig2enc;
  let old = !reference in
  let restore () = reference := old in
  let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  if w * h < pixel_threshold then (if !debug_image_processing then msgf "pixel threshold not met\n%!"; None) else (* (but also, jbig2enc fails on tiny images) *)
  let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
  if size < length_threshold then (if !debug_image_processing then msgf "length threshold not met\n%!"; None) else
  begin
    Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf s;
    match Pdf.lookup_direct pdf "/Filter" (fst !reference) with
    | Some x ->
        if !debug_image_processing then msgf "could not decode - skipping %s length %i\n%!" (Pdfwrite.string_of_pdf x) size;
        restore ();
        None
    | None ->
      let out = Filename.temp_file "cpdf" "convertin.pnm" in
      let out2 = Filename.temp_file "cpdf" "convertout.jbig2" in
      let fh = open_out_bin out in
      let data = match s with Pdf.Stream {contents = _, Pdf.Got d} -> d | _ -> assert false in
        pnm_to_channel_1_inverted fh w h data;
        close_out fh;
        let command = Filename.quote_command ~stdout:out2 path_to_jbig2enc ["-d"; "-p"; out] in
        job command ~temps:[out; out2] (fun retcode ->
          if retcode <> 0 then
            restore ()
          else
            begin
              let result = open_in_bin out2 in
              let newsize = in_channel_length result in
              if newsize < size || force then
                begin
                  if !debug_image_processing then msgf "1bpp to JBIG2 %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
                  reference :=
                    (Pdf.remove_dict_entry
                    (Pdf.add_dict_entry
                      (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                       "/Filter"
                       (Pdf.Name "/JBIG2Decode")) "/DecodeParms"),
                    Pdf.Got (Pdfio.bytes_of_input_channel result)
                end
               else
                begin
                  if !debug_image_processing then msgf "no size reduction\n%!"
                end;
                close_in result
            end;
          remove out;
          remove out2)
  end

let recompress_1bpp_jbig2_lossless ?jbig2dec ~force ~pixel_threshold ~length_threshold ~path_to_jbig2enc pdf s dict reference =
  match recompress_1bpp_jbig2_lossless_job ?jbig2dec ~force ~pixel_threshold ~length_threshold ~path_to_jbig2enc pdf s dict reference with
  | None -> ()
  | Some j -> j.finish (Sys.command j.command)

(* Recompress 1bpp images to lossy jbig2 *)
let preprocess_jbig2_lossy ?jbig2dec ~path_to_jbig2enc ~jbig2_lossy_threshold ~length_threshold ~pixel_threshold ~dpi_threshold inrange highdpi pdf =
 complain_jbig2enc path_to_jbig2enc;
 let objnum_name_pairs = ref [] in
 let process_obj objnum s =
   match s with
   | Pdf.Stream ({contents = dict, _} as reference) ->
       let old = !reference in
       let restore () = reference := old in
       if Hashtbl.mem inrange objnum && (dpi_threshold = 0. || Hashtbl.mem highdpi objnum) then begin match
         Pdf.lookup_direct pdf "/Subtype" dict,
         Pdf.lookup_direct pdf "/BitsPerComponent" dict,
         Pdf.lookup_direct pdf "/ImageMask" dict
       with
       | Some (Pdf.Name "/Image"), Some (Pdf.Integer 1), _
       | Some (Pdf.Name "/Image"), _, Some (Pdf.Boolean true) ->
           let w = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
           let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
           if w * h < pixel_threshold then (if !debug_image_processing then Printf.printf "pixel threshold not met\n%!") else (* (but also, jbig2enc fails on tiny images) *)
           let size = match Pdf.lookup_direct pdf "/Length" dict with Some (Pdf.Integer i) -> i | _ -> 0 in
           if size < length_threshold then (if !debug_image_processing then Printf.printf "length threshold not met\n%!") else
             begin
               Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf s;
               match Pdf.lookup_direct pdf "/Filter" (fst !reference) with
               | Some x ->
                   if !debug_image_processing then Printf.printf "could not decode - skipping %s length %i\n%!" (Pdfwrite.string_of_pdf x) size;
                   restore ()
               | None ->
                   let out = Filename.temp_file "cpdf" "convertin.pnm" in
                   let fh = open_out_bin out in
                   let data = match s with Pdf.Stream {contents = _, Pdf.Got d} -> d | _ -> assert false in
                     pnm_to_channel_1_inverted fh w h data;
                     close_out fh;
                     if !debug_image_processing then Printf.printf "JBIG2Lossy: obj %i is suitable\n%!" objnum;
                     objnum_name_pairs := (objnum, out)::!objnum_name_pairs
             end
       | _ -> () (* not a 1bpp image *)
       end
   | _ -> () (* not a stream *)
 in
   Pdf.objiter process_obj pdf;
   if length !objnum_name_pairs > 10000 then Pdfe.log "Too many jbig2 streams" else
   if length !objnum_name_pairs = 0 then () else
   let jbig2out = Filename.temp_file "cpdf" "jbig2" in
   let retcode =
     let command =
       Filename.quote_command
         path_to_jbig2enc
         ?stderr:(if !debug_image_processing then None else Some Filename.null)
         (["-p"; "-s"; "-d"; "-t"; string_of_float jbig2_lossy_threshold; "-b"; jbig2out] @ map snd !objnum_name_pairs)
     in
       image_command command
   in
   iter remove (map snd !objnum_name_pairs);
   if retcode = 0 then
     begin
       let globals = bytes_of_string (contents_of_file (jbig2out ^ ".sym")) in
       let globalobj =
         Pdf.addobj pdf (Pdf.Stream {contents = Pdf.Dictionary [("/Length", Pdf.Integer (bytes_size globals))], Pdf.Got globals})
       in
         iter2
           (fun (objnum, _) i ->
              let data = bytes_of_string (contents_of_file (jbig2out ^ Printf.sprintf ".%04i" i)) in
              let basic_obj =
                Pdf.Stream
                  {contents =
                     Pdf.Dictionary [("/Length", Pdf.Integer (bytes_size data));
                                     ("/Filter", Pdf.Name "/JBIG2Decode");
                                     ("/DecodeParms", Pdf.Dictionary [("/JBIG2Globals", Pdf.Indirect globalobj)])],
                     Pdf.Got data}
              in
              let dict = match Pdf.lookup_obj pdf objnum with Pdf.Stream {contents = d, _} -> d | _ -> Pdf.Dictionary [] in
                Pdf.addobj_given_num pdf
                 (objnum,
                  (match basic_obj with
                   | Pdf.Stream {contents = Pdf.Dictionary d, data} ->
                       let d' = fold_right (fun (k, v) d -> add k v d) d (match dict with Pdf.Dictionary x -> x | _ -> []) in
                         Pdf.Stream {contents = Pdf.Dictionary d', data}
                   | _ -> assert false)))
           !objnum_name_pairs
           (indx0 !objnum_name_pairs)
     end
   else
     begin
       Pdfe.log "Call to jbig2enc failed"
     end;
   iter (fun i -> remove (jbig2out ^ Printf.sprintf ".%04i" i)) (indx0 !objnum_name_pairs);
   remove (jbig2out ^ ".sym")

let lossless_to_jpeg2000 objnum pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~qlossless2000 ~path_to_convert s dict reference =
  complain_convert path_to_convert;
  (* ImageMagick would convert CMYK to RGB, changing the colours. *)
  if suitable_num pdf dict = 4 then
    begin
      if !debug_image_processing then msgf "skipping CMYK colorspace\n%!";
      None
    end
  else
  match lossless_out pdf ~invert_cmyk:false ~pixel_threshold ~length_threshold ".jp2" s dict reference with
  | None -> None
  | Some (out, out2, _, -2, _, _) ->
      remove out;
      remove out2;
      if !debug_image_processing then msgf "skipping indexed colorspace\n%!";
      None
  | Some (out, out2, size, components, w, h) ->
  let command =
      (Filename.quote_command path_to_convert
        ([out; "-quality"; string_of_float qlossless2000 ^ "%"] @
        (if components = 3 then ["-type"; "truecolor"] else []) @
        [out2]))
  in
  job command ~temps:[out; out2] (fun retcode ->
  if retcode = 0 then
    begin
      try
        let result = open_in_bin out2 in
        let newsize = in_channel_length result in
        let perc_ok = float newsize /. float size < percentage_threshold /. 100. in
        if newsize < size && perc_ok || force then
          begin
            if !debug_image_processing then msgf "lossless to JPEG2000 %i -> %i (%i%%)\n%!" size newsize (int_of_float (float newsize /. float size *. 100.));
            (* Keep /ColorSpace, which may have an ICC profile. It overrides the
               one in the JPEG2000 data. *)
            reference :=
              (Pdf.add_dict_entry
                (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                 "/Filter"
                 (Pdf.Name "/JPXDecode")),
              Pdf.Got (Pdfio.bytes_of_input_channel result)
          end
        else
          begin
            if !debug_image_processing then msgf "no size reduction\n%!"
          end;
          close_in result
      with
        e ->
          if !debug_image_processing then msgf "Failed with %S\n%!" (Printexc.to_string e);
          remove out;
          remove out2
    end
  else
    if !debug_image_processing then msgf "Return code not zero\n%!";
  remove out;
  remove out2)

let process
  ~force ~q ~qlossless ~qlossless2000 ~onebppmethod ~jbig2_lossy_threshold ~length_threshold ~percentage_threshold ~pixel_threshold ~dpi_threshold
  ~factor ~interpolate ~jpeg_to_jpeg_scale ~jpeg_to_jpeg_dpi ~path_to_jbig2dec ~path_to_jbig2enc ~path_to_convert range pdf
=
  let inrange =
    match images ~inline:false pdf range with
    | `List l -> hashset_of_list (map (function `Assoc (("Object", `Int i)::_) -> i | _ -> assert false) l)
    | _ -> assert false
  in
  let highdpi, target_dpi_info =
    let objnums, dpi =
      if dpi_threshold = 0. && factor > 0. && jpeg_to_jpeg_dpi = 0. then ([], []) else
        let results = image_resolution ~inline:false pdf range max_float in
          (*iter (fun (_, _, _, _, wdpi, hdpi, objnum) -> msgf "From image_resolution %f %f %i\n" wdpi hdpi objnum) results;*)
          let cmp (_, _, _, _, _, _, a) (_, _, _, _, _, _, b) = compare a b in
          let sets = collate cmp (sort cmp results) in
          let heads = map hd (map (sort (fun (_, _, _, _, a, b, _) (_, _, _, _, c, d, _) -> compare (fmin a b) (fmin c d))) sets) in
          (*iter (fun (_, _, _, _, wdpi, hdpi, objnum) -> msgf "Lowest resolution exemplar %f %f %i\n" wdpi hdpi objnum) heads;*)
          let needed = keep (fun (_, _, _, _, wdpi, hdpi, objnum) -> fmin wdpi hdpi > dpi_threshold) heads in
          (*iter (fun (_, _, _, _, wdpi, hdpi, objnum) -> msgf "keep %f %f %i\n" wdpi hdpi objnum) needed;*)
            map (fun (_, _, _, _, _, _, objnum) -> objnum) needed,
            map (fun (_, _, _, _, wdpi, hdpi, objnum) -> (objnum, fmin wdpi hdpi)) heads
            (*iter (fun (x, d) -> msgf "obj %i at %f dpi\n" x d) r; r*)
    in
      hashset_of_list objnums, hashtable_of_dictionary dpi
  in
  begin match onebppmethod with "JBIG2Lossy" ->
    let jbig2dec = match path_to_jbig2dec with "" -> None | s -> Some s in
      preprocess_jbig2_lossy ?jbig2dec ~path_to_jbig2enc ~jbig2_lossy_threshold ~dpi_threshold ~length_threshold ~pixel_threshold inrange highdpi pdf | _ -> ()
  end;
  let nobjects = Pdf.objcard pdf in
  let ndone = ref 0 in
  let process_obj objnum s =
    match s with
    | Pdf.Stream ({contents = dict, _} as reference) ->
        ndone += 1;
        if Hashtbl.mem inrange objnum && (dpi_threshold = 0. || Hashtbl.mem highdpi objnum) then begin match
          Pdf.lookup_direct pdf "/Subtype" dict,
          Pdf.lookup_direct pdf "/Filter" dict,
          Pdf.lookup_direct pdf "/BitsPerComponent" dict,
          Pdf.lookup_direct pdf "/ImageMask" dict
        with
        | Some (Pdf.Name "/Image"), Some (Pdf.Name "/DCTDecode" | Pdf.Array [Pdf.Name "/DCTDecode"]), _, _ ->
            if q < 100. || jpeg_to_jpeg_scale <> 100. || jpeg_to_jpeg_dpi <> 0.  then
              begin
                if !debug_image_processing then msgf "(%i/%i) Object %i (JPEG)... %!" !ndone nobjects objnum;
                jpeg_to_jpeg_wrapper objnum pdf ~force ~target_dpi_info ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~jpeg_to_jpeg_dpi ~interpolate ~q ~path_to_convert s dict reference
              end
            else
              None
        | Some (Pdf.Name "/Image"), Some (Pdf.Name "/JPXDecode" | Pdf.Array [Pdf.Name "/JPXDecode"]), _, _ ->
            if qlossless2000 < 0. then
              begin
                if !debug_image_processing then msgf "(%i/%i) Object %i (JPEG2000)... %!" !ndone nobjects objnum;
                jpeg2000_to_jpeg2000_wrapper objnum pdf ~force ~target_dpi_info ~pixel_threshold ~length_threshold ~percentage_threshold ~jpeg_to_jpeg_scale ~jpeg_to_jpeg_dpi ~interpolate ~q:~-.qlossless2000 ~path_to_convert s dict reference
              end
            else
              None
        | Some (Pdf.Name "/Image"), _, Some (Pdf.Integer 1), _
        | Some (Pdf.Name "/Image"), _, _, Some (Pdf.Boolean true) ->
            let jbig2dec = match path_to_jbig2dec with "" -> None | s -> Some s in
              begin match onebppmethod with
              | "JBIG2" ->
                  begin
                    if !debug_image_processing then msgf "(%i/%i) Object %i (1bpp)... %!" !ndone nobjects objnum;
                    (* For now, for this and all 1bpp, force is always set to true. This is because
                    restore () can't restore the old compression, and things would end up
                    flated, which is worse than unchanged. In any event, it fits in well with
                    the behaviour of the jbig2lossy pre-processor, which always forces. TODO: In
                    the case of malformed or odd files where the decoding fails restore still isn't
                    good enough. But we don't have an example yet. *)
                    recompress_1bpp_jbig2_lossless_job ?jbig2dec ~force:true ~pixel_threshold ~length_threshold ~path_to_jbig2enc pdf s dict reference
                  end
              | "CCITT" ->
                  begin
                    if !debug_image_processing then msgf "(%i/%i) Object %i (1bpp)... %!" !ndone nobjects objnum;
                    recompress_1bpp_ccitt_lossless ?jbig2dec ~force:true ~pixel_threshold ~length_threshold pdf s dict reference;
                    None
                  end
              | "CCITTG4" ->
                  begin
                    if !debug_image_processing then msgf "(%i/%i) Object %i (1bpp)... %!" !ndone nobjects objnum;
                    recompress_1bpp_ccittg4_lossless ?jbig2dec ~force:true ~pixel_threshold ~length_threshold pdf s dict reference;
                    None
                  end
              | "JBIG2Lossy" -> None
              | "None" -> None
              | s -> error ("unknown 1bpp method " ^ s)
              end
        | Some (Pdf.Name "/Image"), _, _, _ ->
            (* FIXME Define a proper data type to replace the mess of numbers for classification of lossless transforms. Also above for JPEG. *)
            if qlossless < 101. then
              begin
                if !debug_image_processing then msgf "(%i/%i) Object %i (lossless)... %!" !ndone nobjects objnum;
                lossless_to_jpeg pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~qlossless ~path_to_convert s dict reference
              end
            else if qlossless2000 < 101. then
              begin
                if !debug_image_processing then msgf "(%i/%i) Object %i (lossless)... %!" !ndone nobjects objnum;
                lossless_to_jpeg2000 objnum pdf ~force ~pixel_threshold ~length_threshold ~percentage_threshold ~qlossless2000 ~path_to_convert s dict reference
              end
            else
              begin
                if factor < 101. then
                  begin
                    if !debug_image_processing then msgf "(%i/%i) Object %i (lossless)... %!" !ndone nobjects objnum;
                    if factor < 0. then
                      lossless_resample_target_dpi objnum pdf ~force ~pixel_threshold ~length_threshold ~factor:~-.factor ~target_dpi_info ~interpolate ~path_to_convert s dict reference
                    else
                      lossless_resample pdf ~force ~pixel_threshold ~length_threshold ~factor ~interpolate ~path_to_convert s dict reference
                  end
                else
                  None
              end
        | _ -> None (* not an image *)
        end
        else
          None
    | _ -> ndone += 1; None (* not a stream *)
  in
    run_steps (fun step -> Pdf.objiter (fun objnum s -> step (fun () -> process_obj objnum s)) pdf)

let redact_lossless pdf ~path_to_convert (minx, miny, maxx, maxy) ~color s dict reference =
  complain_convert path_to_convert;
  let in_components = test_components pdf dict in
  let in_bpc = test_bpc pdf dict in
  let out3 = Filename.temp_file "cpdf" "dimens" in 
  match lossless_out pdf ~invert_cmyk:false ~pixel_threshold:0 ~length_threshold:0 ".png" s dict reference with
  | None -> false
  | Some (out, out2, size, components, w, h) ->
  let retcode =
    let command = 
      (Filename.quote_command path_to_convert
        ((if components = 4 then ["-depth"; "8"; "-size"; string_of_int w ^ "x" ^ string_of_int h] else []) @ [out] @
        (if components = 1 then ["-define"; "png:color-type=0"; "-colorspace"; "Gray"; "-fill"; magick_color_1bpp color]
         else if components = 3 then ["-define"; "png:color-type=2"; "-colorspace"; "sRGB"; "-fill"; magick_color color]
         else if components = 4 then ["-colorspace"; "CMYK"; "-fill"; magick_color color] else []) @
        ["-stroke"; "none"; "-draw"; (Printf.sprintf "rectangle %f,%f %f,%f" minx (float_of_int h -. miny) maxx (float_of_int h -. maxy))] @ 
        (if components = 4 then ["-write"] else []) @ [out2] @
        (if components = 4 then ["-format"; "%w %h"; "info:"] else [])))
      ^
        (if components = 4 then " >" ^ out3 else "") (* Quoting would mangle redirection. *)
    in
      image_command command
  in
  try
  if retcode = 0 then
    begin
      let result = open_in_bin out2 in
        match rev (explode out2) with
        | 'k'::'y'::'m'::'c'::_ ->
          (* We have '.cmyk' not '.png' returned. *)
          let new_w, new_h = read_info_dimensions out3 in
          let dict =
            Pdf.remove_dict_entry
              (Pdf.remove_dict_entry
                (Pdf.add_dict_entry
                  (Pdf.add_dict_entry dict "/Height" (Pdf.Integer new_h))
                  "/Width" (Pdf.Integer new_w))
                "/DecodeParms")
              "/Filter"
          in
            reference := (dict, Pdf.Got (Pdfio.bytes_of_input_channel result));
            true
        | _ -> 
          (match fst (obj_of_png_data ~importing:false pdf (Pdfio.bytes_of_input_channel result)) with
          | Pdf.Stream {contents = Pdf.Dictionary d, data} as s ->
              let out_components = test_components pdf s in
              let out_bpc = test_bpc pdf s in
              let rgb_to_grey_special =
                let was_rgb =
                  match Pdf.lookup_direct pdf "/ColorSpace" dict with
                  | Some (Pdf.Name ("/DeviceRGB" | "/CalRGB")) -> true
                  | _ -> false
                in
                  in_bpc = out_bpc && in_components = 3 && out_components = 1 && was_rgb
              in
              if (out_components <> in_components || in_bpc <> out_bpc) && not rgb_to_grey_special then
                begin
                  if !debug_image_processing then Printf.printf "wrong bpc / components returned. Skipping.\n%!";
                  close_in result;
                  remove out;
                  remove out2;
                  remove out3;
                  false
                end
              else
                begin
                  let d' = fold_right (fun (k, v) d -> if k <> "/ColorSpace" || rgb_to_grey_special then add k v d else d) d (match dict with Pdf.Dictionary x -> x | _ -> []) in
                    reference := (Pdf.Dictionary d', data);
                    close_in result;
                    remove out;
                    remove out2;
                    remove out3;
                    true
                end
          | _ -> assert false)
    end
    else
      begin
        remove out;
        remove out2;
        remove out3;
        false
      end
  with e ->
    if !debug_image_processing then Printf.printf "Unable: %S\n" (Printexc.to_string e);
    remove out;
    remove out2;
    remove out3;
    false

let redact_jpeg pdf ~path_to_convert (minx, miny, maxx, maxy) ~color s dict reference =
  complain_convert path_to_convert;
  Pdf.getstream s;
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  let out = Filename.temp_file "cpdf" "convertin.jpg" in
  let out2 = Filename.temp_file "cpdf" "convertout.jpg" in
  let components = suitable_num pdf dict in
  let fh = open_out_bin out in
    begin match s with Pdf.Stream {contents = _, Pdf.Got d} -> Pdfio.bytes_to_output_channel fh d | _ -> () end;
    close_out fh;
    let retcode =
      (* Remove all metadata except any ICC profile: EXIF (which may contain a
         thumbnail of the unredacted image), XMP, IPTC, and comments. *)
      let command =
        Filename.quote_command path_to_convert
          ([out; "+profile"; "!icc,*"; "+set"; "comment"; "-stroke"; "none"; "-fill"; magick_color color; "-draw"; (Printf.sprintf "rectangle %f,%f %f,%f" minx (float_of_int h -. miny) maxx (float_of_int h -. maxy))] @ (if components = 3 then ["-define"; "colorspace:auto-grayscale=false"; "-type"; "truecolor"] else []) @ [out2])
      in
        image_command command
    in
    if retcode = 0 then
      begin
        try
          let result = open_in_bin out2 in
          let data = Pdfio.bytes_of_input_channel result in
          let newsize = bytes_size data in
            reference := (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize), Pdf.Got data);
            close_in result;
            remove out;
            remove out2;
            true
       with e ->
         if !debug_image_processing then Printf.printf "Error %S\n%!" (Printexc.to_string e);
         remove out;
         remove out2;
         false
      end
    else
      begin
        if !debug_image_processing then Printf.printf "external process failed\n%!";
        remove out;
        remove out2;
        false
      end

let redact_jpeg2000 pdf ~path_to_convert (minx, miny, maxx, maxy) ~color s dict reference =
  complain_convert path_to_convert;
  let h = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
  Pdf.getstream s;
  let out = Filename.temp_file "cpdf" "convertin.jp2" in
  let out2 = Filename.temp_file "cpdf" "convertout.jp2" in
  let fh = open_out_bin out in
    begin match s with Pdf.Stream {contents = _, Pdf.Got d} -> Pdfio.bytes_to_output_channel fh d | _ -> () end;
    close_out fh;
    let retcode =
      let command = 
        Filename.quote_command path_to_convert ([out; "-stroke"; "none"; "-fill"; magick_color color; "-draw"; (Printf.sprintf "rectangle %f,%f %f,%f" minx (float_of_int h -. miny) maxx (float_of_int h -. maxy)); out2])
      in
        image_command command
    in
    if retcode = 0 then
      begin
        try
          let result = open_in_bin out2 in
          let newsize = in_channel_length result in
          let data = Pdfio.bytes_of_input_channel result in
            reference := Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize), Pdf.Got data;
            close_in result;
            remove out;
            remove out2;
            true
       with e ->
         if !debug_image_processing then Printf.printf "Error %S\n%!" (Printexc.to_string e);
         remove out;
         remove out2;
         false
      end
    else
      begin
        if !debug_image_processing then Printf.printf "external process failed\n%!";
        remove out;
        remove out2;
        false
      end

let redact_1bpp ?jbig2dec ~path_to_jbig2enc ~path_to_convert (minx, miny, maxx, maxy) ~color pdf s dict reference was_jbig2 =
  complain_convert path_to_convert;
  Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf s;
  match Pdf.lookup_direct pdf "/Filter" (fst !reference) with
  | Some x ->
      if !debug_image_processing then Printf.printf "%S Unable to decompress\n%!" (Pdfwrite.string_of_pdf x);
      false
  | None ->
      let width = match Pdf.lookup_direct pdf "/Width" dict with Some (Pdf.Integer i) -> i | _ -> error "bad width" in
      let height = match Pdf.lookup_direct pdf "/Height" dict with Some (Pdf.Integer i) -> i | _ -> error "bad height" in
      let idat =
        let data =
          match s with Pdf.Stream {contents = _, Pdf.Got data} -> data
          | _ -> mkbytes 0
        in
        let i = Pdfio.input_of_bytes data in
        let io, br = Pdfio.input_output_of_bytes (bytes_size data + height) in
          for _ = 1 to height do
            io.output_byte 0; (* PNG filter byte *)
            for _ = 1 to (width + 7) / 8 do io.output_byte (i.input_byte ()) done
          done;
          Pdfcodec.encode_flate (Pdfio.extract_bytes_from_input_output io br)
      in
      let png = {Cpdfpng.width; height; bitdepth = 1; colortype = 0; palette = None; transparency = None; idat} in 
      let out = Filename.temp_file "cpdf" "convertin.png" in
      let out2 = Filename.temp_file "cpdf" "convertout.png" in
      let fh = open_out_bin out in
      let o = Pdfio.output_of_channel fh in 
        Cpdfpng.write_png png o;
        close_out fh;
      let retcode =
        let command = 
          Filename.quote_command path_to_convert
             ([out; "-stroke"; "none"; "-fill"; magick_color color; "-draw";
               (Printf.sprintf "rectangle %f,%f %f,%f" minx (float_of_int height -. miny) maxx (float_of_int height -. maxy));
               "-depth"; "1"; out2])
        in
          image_command command
      in
        if retcode > 0 then
          begin
            remove out;
            remove out2;
            false
          end
        else
          let inpng, err =
            try
              Pdfcodec.decode_flate ((Cpdfpng.read_png ~importing:false (Pdfio.input_of_channel (open_in_bin out2))).idat), false
            with
              _ ->
                remove out;
                remove out2;
                mkbytes 0, true
          in
          if err then false else
          let i = Pdfio.input_of_bytes inpng in
          let io, br = Pdfio.input_output_of_bytes (bytes_size inpng - height) in
          for _ = 1 to height do
            ignore (i.input_byte ()); (* Skip PNG filter byte *)
            for _ = 1 to (width + 7) / 8 do io.output_byte (i.input_byte ()) done
          done;
          let data = Pdfio.extract_bytes_from_input_output io br in
          let newsize = bytes_size data in
            begin match s with
            | Pdf.Stream {contents = (dict, _)} ->
              reference := Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize), Pdf.Got data;
            | _ -> ()
            end;
            if was_jbig2 then
              begin
                (* Compress JBIG2 with JBIG2enc *)
                let out' = Filename.temp_file "cpdf" "convertin.pnm" in
                let out2' = Filename.temp_file "cpdf" "convertout.jbig2" in
                let fh = open_out_bin out in
                let data = match s with Pdf.Stream {contents = _, Pdf.Got d} -> d | _ -> assert false in
                  pnm_to_channel_1_inverted fh width height data;
                  close_out fh;
                  let retcode =
                    let command = Filename.quote_command ~stdout:out2 path_to_jbig2enc ["-d"; "-p"; out] in
                      image_command command
                  in
                    if retcode <> 0 then
                      begin
                        remove out;
                        remove out2;
                        remove out';
                        remove out2';
                        false
                      end
                    else
                      let result = open_in_bin out2 in
                      let newsize = in_channel_length result in
                        reference :=
                          (Pdf.remove_dict_entry
                          (Pdf.add_dict_entry
                            (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                             "/Filter"
                             (Pdf.Name "/JBIG2Decode")) "/DecodeParms"),
                          Pdf.Got (Pdfio.bytes_of_input_channel result);
                        remove out;
                        remove out2;
                        remove out';
                        remove out2';
                        true
              end
            else
              begin
                (* Compress CCITTG4 *)
                let compressed = Pdfcodec.encode_ccittg4 width height data in
                let newsize = bytes_size compressed in
                  reference :=
                    (Pdf.add_dict_entry
                    (Pdf.add_dict_entry
                      (Pdf.add_dict_entry dict "/Length" (Pdf.Integer newsize))
                       "/Filter"
                       (Pdf.Array [Pdf.Name "/CCITTFaxDecode"])) "/DecodeParms" (Pdf.Array [Pdf.Dictionary [("/K", Pdf.Integer ~-1); ("/Columns", Pdf.Integer width)]])),
                    Pdf.Got (compressed);
                  remove out;
                  remove out2;
                  true
              end

let redact pdf ~objnum ~path_to_jbig2dec ~path_to_convert ~path_to_jbig2enc ~color ~path =
  let s = Pdf.lookup_obj pdf objnum in
  let result b =
    if !debug_image_processing then Printf.printf "%s\n%!" (if b then "done." else "failed, whole image will be removed.")
  in
    match s with
    | Pdf.Stream ({contents = dict, _} as reference) ->
        begin match
          Pdf.lookup_direct pdf "/Subtype" dict,
          Pdf.lookup_direct pdf "/Filter" dict,
          Pdf.lookup_direct pdf "/BitsPerComponent" dict,
          Pdf.lookup_direct pdf "/ImageMask" dict
        with
        | Some (Pdf.Name "/Image"), Some (Pdf.Name "/DCTDecode" | Pdf.Array [Pdf.Name "/DCTDecode"]), _, _ ->
            if !debug_image_processing then Printf.printf "Processing image %i for redaction (JPEG)... %!" objnum;
            let r = redact_jpeg pdf ~path_to_convert path ~color s dict reference in
              result r; r
        | Some (Pdf.Name "/Image"), Some (Pdf.Name "/JPXDecode" | Pdf.Array [Pdf.Name "/JPXDecode"]), _, _ ->
              if !debug_image_processing then Printf.printf "Processing image %i for redaction (JPEG2000)... %!" objnum;
              let r = redact_jpeg2000 pdf ~path_to_convert path ~color s dict reference in
                result r; r
        | Some (Pdf.Name "/Image"), _, Some (Pdf.Integer 1), _
        | Some (Pdf.Name "/Image"), _, _, Some (Pdf.Boolean true) ->
            if !debug_image_processing then Printf.printf "Processing image %i for redaction (1bpp)... %!" objnum;
            let jbig2dec = match path_to_jbig2dec with "" -> None | s -> Some s in
            let was_jbig2 =
              match Pdf.lookup_direct pdf "/Filter" dict with
              | Some (Pdf.Name "/JBIG2Decode") | Some (Pdf.Array [Pdf.Name "/JBIG2Decode"]) -> true
              | _ -> false
            in
              let r = redact_1bpp ?jbig2dec ~path_to_jbig2enc ~path_to_convert path ~color pdf s dict reference was_jbig2 in
                result r; r
        | Some (Pdf.Name "/Image"), _, _, _ ->
            if !debug_image_processing then Printf.printf "Processing image %i for redaction (lossless)... %!" objnum;
            let r = redact_lossless pdf ~path_to_convert path ~color s dict reference in
              result r; r
        | _ -> Pdfe.log "Cpdfimage.redact: not an image"; false
        end
    | _ -> Pdfe.log "Cpdfimage.redact: not a stream"; false
