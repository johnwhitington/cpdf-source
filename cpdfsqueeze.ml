open Pdfutil
open Pdfio

(* Recompress anything which isn't compressed (or compressed with old-fashioned
   mechanisms), unless it's metadata. If there is no compression, or bad
   compression with /FlateDecode, decode the stream and return true: it is to
   be compressed. *)
let prepare_recompress_stream pdf = function
  | Pdf.Stream {contents = (dict, _)} as stream ->
      begin match
        Pdf.lookup_direct pdf "/Filter" dict, 
        Pdf.lookup_direct pdf "/Type" dict
      with
      | _, Some (Pdf.Name "/Metadata") -> false
      | (  None
         | Some (Pdf.Name ("/ASCIIHexDecode" | "/ASCII85Decode" | "/LZWDecode" | "/RunLengthDecode"))
         | Some (Pdf.Array []
         | Pdf.Array (Pdf.Name ("/ASCIIHexDecode" | "/ASCII85Decode" | "/LZWDecode" | "/RunLengthDecode")::_)
        )), _ ->
           begin try Pdfcodec.decode_pdfstream_until_unknown pdf stream with _ -> Pdfe.log "Warning: Skipping re-encoding of a stream\n" end;
           true
      | _ -> false
      end
  | _ -> assert false

(* Decode the streams to be compressed, then compress them all together, which
may be done in parallel. *)
let recompress_pdf pdf =
  if not (Pdfcrypt.is_encrypted pdf) then
    begin
      let to_compress = ref [] in
        Pdf.iter_stream
          (fun stream -> if prepare_recompress_stream pdf stream then to_compress := stream :: !to_compress)
          pdf;
        Pdfcodec.encode_pdfstreams ~only_if_smaller:true pdf Pdfcodec.Flate (rev !to_compress)
    end;
    pdf

(* The streams of a PDF, in the order Pdf.iter_stream visits them. *)
let streams_of_pdf pdf =
  let streams = ref [] in
    Pdf.iter_stream (fun s -> streams := s :: !streams) pdf;
    rev !streams

let decompress_pdf pdf =
  if not (Pdfcrypt.is_encrypted pdf) then
    begin
      Pdfcodec.predecode_flate pdf (streams_of_pdf pdf);
      Pdf.iter_stream (Pdfcodec.decode_pdfstream_until_unknown pdf) pdf
    end;
    pdf

(* Equality on PDF objects *)
let pdfobjeq pdf (xnum, x) (ynum, y) =
  begin match x with Pdf.Stream _ -> Pdf.getstream x | _ -> () end;
  begin match y with Pdf.Stream _ -> Pdf.getstream y | _ -> () end;
  compare x y

(* Given (objnum, obj) pairs remove from the list any which can be easily
   detected to be unique. Do this by:

  1. Calculating the hash for all the objects and make triples.
  2. Sort & Collate with custom comparison function. (it's now cheap, because these are only hashes)
  3. Remove the length 1 lists

The (objnum, obj, hash) triples are returned, so that the caller can sort on
the hash before comparing whole objects. *)

(* The number of elements in an object, counting into arrays and
   dictionaries. Hashtbl.hash_param looks only at the beginning of an object,
   so long arrays which begin the same way would otherwise hash alike, and
   then be compared in full. *)
let rec object_size = function
  | Pdf.Array a -> fold_left (fun n x -> n + object_size x) 1 a
  | Pdf.Dictionary d -> fold_left (fun n (_, x) -> n + object_size x) 1 d
  | _ -> 1

(* The hash of an object. A stream is hashed by its dictionary and the length
   of its data, not by the data itself: a stream not yet read (for example,
   any stream of an encrypted file) holds its position in the file, so two
   identical streams would hash differently and never be compared. *)
let squeeze_hash = function
  | Pdf.Stream {contents = (dict, data)} ->
      let length =
        match data with
        | Pdf.Got b -> bytes_size b
        | Pdf.ToGet t -> Pdf.length_of_toget t
      in
        Hashtbl.hash_param 256 256 (dict, length)
  | obj -> Hashtbl.hash (Hashtbl.hash_param 256 256 obj, object_size obj)

let remove_unique_objects pairs =
  let triples = map (fun (objnum, obj) -> (objnum, obj, squeeze_hash obj)) pairs in
  let cmp (_, _, a) (_, _, b) = Int.compare a b in
    flatten (keep (function [_] -> false | _ -> true) (collate cmp (sort cmp triples)))

let really_squeeze pdf =
  let objs = ref [] in
    Pdf.objiter (fun objnum _ -> objs := (objnum, Pdf.lookup_obj pdf objnum) :: !objs) pdf;
    let toprocess = remove_unique_objects !objs in
    (* Sort on the hash first, so that whole objects are compared only when
       their hashes are equal. *)
    let cmp (an, a, ah) (bn, b, bh) =
      match Int.compare ah bh with 0 -> pdfobjeq pdf (an, a) (bn, b) | c -> c
    in
    let toprocess =
      map
        (map (fun (n, o, _) -> (n, o)))
        (keep (function [_] -> false | _ -> true) (collate cmp (sort cmp toprocess)))
    in
      (* Remove any pools of objects which are page objects, since Adobe Reader
       * gets confused when there are duplicate page objects. *)
      let toprocess =
        option_map
          (function
             [] -> assert false
           | (_, h)::_ as l ->
               match Pdf.lookup_direct pdf "/Type" h with
                 Some (Pdf.Name "/Page") -> None
               | _ -> Some l)
          toprocess
      in
      (* Remove any pools of objects which are annotations, because the PDF spec
      says annotations may not be shared between pages. *)
      let toprocess =
        option_map
          (function
             [] -> assert false
           | (_, h)::_ as l ->
               match Pdf.lookup_direct pdf "/Subtype" h with
                 Some (Pdf.Name (  "/Text" | "/Link" | "/FreeText"
                                 | "/Line" | "/Square" | "/Circle"
                                 | "/Polygon" | "/PolyLine" | "/Highlight"
                                 | "/Underline" | "/Squiggly" | "/StrikeOut"
                                 | "/Caret" | "/Stamp" | "/Ink"
                                 | "/Popup" | "/FileAttachment" | "/Sound"
                                 | "/Movie" | "/Screen" |  "/Widget"
                                 | "/PrinterMark" | "/TrapNet" | "/3D"
                                 | "/Redact" | "/Projection" | "/RichMedia")) -> None
               | _ -> Some l)
          toprocess
      in
        let pdfr = ref pdf in
        let changetable = Hashtbl.create 512 in
          iter
            (function [] -> assert false | (h, _)::t ->
               iter (fun (e, _) -> Hashtbl.add changetable e h; Pdf.removeobj pdf e) t)
            toprocess;
          pdfr := Pdf.renumber ~preserve_order:true changetable !pdfr;
          pdf.Pdf.root <- !pdfr.Pdf.root;
          pdf.Pdf.objects <- !pdfr.Pdf.objects;
          pdf.Pdf.trailerdict <- !pdfr.Pdf.trailerdict

let xobjects_done = Hashtbl.create 16

(* The size of a stream as it would be written: its data; its dictionary,
since a /Filter entry may cost more than compression saves on a tiny stream;
and about 55 bytes for "n 0 obj", "stream", "endstream", "endobj" and its xref
entry, which matters when one stream replaces several. *)
let stream_size = function
  | Pdf.Stream {contents = (dict, data)} ->
      55 + String.length (Pdfwrite.string_of_pdf dict) +
        begin match data with
        | Pdf.Got b -> bytes_size b
        | Pdf.ToGet t -> Pdf.length_of_toget t
        end
  | _ -> 0

(* Look up a page attribute which may be inherited from the page tree. The depth
   limit guards against a malformed tree with a cycle. *)
let lookup_inherited pdf key d =
  let rec find depth d =
    match Pdf.lookup_direct pdf key d with
    | Some x -> Some x
    | None when depth > 0 ->
        begin match Pdf.lookup_direct pdf "/Parent" d with
        | Some p -> find (depth - 1) p
        | None -> None
        end
    | None -> None
  in
    find 256 d

(* Parse a content stream object, apply [f] to its operators, and write the
   result back into the same stream, noting how to undo the change. If this
   fails, for example on malformed content, the stream is left as it was. *)
let rewrite_content_stream f note pdf objnum mediabox resources =
  let obj = Pdf.lookup_obj pdf objnum in
  (* Parsing decodes the stream in place, so keep the original in case the
     rewrite turns out to be no smaller. *)
  let original =
    match obj with Pdf.Stream str -> !str | _ -> failwith "rewrite_content_stream"
  in
  let original_size = stream_size (Pdf.Stream (ref original)) in
    match
      Pdfops.stream_of_ops
        (f pdf mediabox resources (Pdfops.parse_operators pdf resources [Pdf.Indirect objnum]))
    with
    | exception e ->
        begin match obj with Pdf.Stream str -> str := original | _ -> () end;
        Pdfe.log (Printf.sprintf "Squeeze: leaving content stream %i as it is (%s)\n" objnum (Printexc.to_string e))
    | newstream ->
    begin match newstream with
      Pdf.Stream {contents = (_, Pdf.Got data)} ->
        (* Put replacement data in original stream, and overwrite /Length *)
        begin match obj with
          Pdf.Stream ({contents = (d, _)} as str) ->
            str :=
              (Pdf.add_dict_entry d "/Length" (Pdf.Integer (bytes_size data)),
               Pdf.Got data);
            note obj original_size (fun () -> str := original)
        | _ -> failwith "rewrite_content_stream"
        end
    | _ -> failwith "rewrite_content_stream"
    end

(* Squeeze the form xobject at objnum, and any forms it uses.

A form with no /Resources may rely on the resources of the page that uses it
(allowed before PDF 1.2, and seen illegally in later files). We use only the
form's own resources, which is safe: if parsing fails for want of a resource
(say, an inline image's colour space), rewrite_content_stream leaves the stream
as it was; and Cpdfcontent.compress keeps any operator whose resource it cannot
find. *)
let rec process_form_xobject f note pdf objnum =
  if Hashtbl.mem xobjects_done objnum then () else
    begin
      Hashtbl.replace xobjects_done objnum ();
      let obj = Pdf.lookup_obj pdf objnum in
        begin match Pdf.lookup_chain pdf obj ["/Resources"; "/XObject"] with
        | Some (Pdf.Dictionary d) ->
            iter (function (k, Pdf.Indirect i) -> process_form_xobject f note pdf i | _ -> ()) d
        | _ -> ()
        end;
        match Pdf.lookup_direct pdf "/Subtype" obj with
          Some (Pdf.Name "/Form") ->
            let resources =
              match Pdf.lookup_direct pdf "/Resources" obj with
                Some d -> d
              | None -> Pdf.Dictionary []
            in
            let mediabox =
              match Pdf.lookup_direct pdf "/BBox" obj with
              | Some x -> x
              | None -> Pdf.Array [Pdf.Integer 0; Pdf.Integer 0; Pdf.Integer 612; Pdf.Integer 792]
            in
              rewrite_content_stream f note pdf objnum mediabox resources
        | _ -> ()
    end

(* The glyph procedures of a Type3 font. A procedure shared between fonts is
   processed once. *)
let charprocs_done = Hashtbl.create 16

let process_type3_charprocs f note pdf font =
  let resources =
    match Pdf.lookup_direct pdf "/Resources" font with
    | Some d -> d
    | None -> Pdf.Dictionary []
  in
  let mediabox =
    match Pdf.lookup_direct pdf "/FontBBox" font with
    | Some x -> x
    | None -> Pdf.Array [Pdf.Integer 0; Pdf.Integer 0; Pdf.Integer 1000; Pdf.Integer 1000]
  in
    match Pdf.lookup_direct pdf "/CharProcs" font with
    | Some (Pdf.Dictionary procs) ->
        iter
          (function
           | (_, Pdf.Indirect i) when not (Hashtbl.mem charprocs_done i) ->
               Hashtbl.replace charprocs_done i ();
               begin match Pdf.lookup_obj pdf i with
               | Pdf.Stream _ -> rewrite_content_stream f note pdf i mediabox resources
               | _ -> ()
               end
           | _ -> ())
          procs
    | _ -> ()

(* For a list of indirects representing content streams, make sure that none of
them are duplicated in the PDF. This indicates sharing, which parsing and
rewriting the streams might destroy, thus making the file bigger. [counts]
maps each content stream number to the number of times pages use it. *)
let no_duplicates counts stream_numbers =
  List.for_all
    (fun n -> (match Hashtbl.find_opt counts n with Some c -> c | None -> 0) < 2)
    stream_numbers

(* Parse the operators of some content streams, leaving the streams as they
were. Pdfops.parse_operators decodes them in place; the page is then given a
new content stream, but the old, decoded one would stay in memory until it is
removed as unreferenced after squeezing. *)
let parse_operators_restoring pdf resources streams =
  let saved =
    option_map
      (fun s -> match Pdf.direct pdf s with Pdf.Stream r -> Some (r, !r) | _ -> None)
      streams
  in
    let restore () = iter (fun (r, v) -> r := v) saved in
      match Pdfops.parse_operators pdf resources streams with
      | ops -> restore (); ops
      | exception e -> restore (); raise e

(* Give a list of content stream numbers, given a page reference number *)
let content_streams_of_page pdf refnum =
  match Pdf.direct pdf (Pdf.lookup_obj pdf refnum) with
    Pdf.Dictionary dict ->
      begin match lookup "/Contents" dict with
        Some (Pdf.Indirect i) -> [i]
      | Some (Pdf.Array x) ->
          option_map (function Pdf.Indirect i -> Some i | _ -> None) x
      | _ -> []
      end
  | _ -> []

(* New content streams are compressed in batches of about this many bytes as
they are made, rather than all at once at the end, so that the uncompressed
data of every page is not in memory at the same time. *)
let compress_batch_size = 8 * 1024 * 1024

(* For each object in the PDF marked with /Type /Page, for each /Contents
indirect reference or array of such, decode and recode that content stream. [f]
is applied to the operators of each page, and [f_unknown] to those of each Form
XObject and Type3 glyph procedure, whose starting graphics state is the one in
force where they are drawn, which we do not know. *)
let process_all_content_streams f f_unknown pdf =
  let page_reference_numbers = Pdf.page_reference_numbers pdf in
  let pending = ref [] and pending_size = ref 0 in
  (* Compress as recompress_pdf would do at the end. Then undo any rewrite
     which is not smaller than what it replaced. *)
  let compress_pending () =
    if !pending <> [] && not (Pdfcrypt.is_encrypted pdf) then
      begin
        Pdfcodec.encode_pdfstreams
          ~only_if_smaller:true pdf Pdfcodec.Flate (map (fun (s, _, _) -> s) (rev !pending));
        iter
          (fun (stream, original_size, undo) ->
             if stream_size stream >= original_size then undo ())
          !pending
      end;
    pending := [];
    pending_size := 0
  in
  (* Note a new, uncompressed stream, the size of the data it replaces, and how
     to undo the rewrite. *)
  let note stream original_size undo =
    pending := (stream, original_size, undo) :: !pending;
    pending_size += stream_size stream;
    if !pending_size > compress_batch_size then compress_pending ()
  in
    let content_stream_counts = Hashtbl.create 1024 in
      iter
        (fun n ->
           Hashtbl.replace content_stream_counts n
             (match Hashtbl.find_opt content_stream_counts n with Some c -> c + 1 | None -> 1))
        (flatten (map (content_streams_of_page pdf) page_reference_numbers));
      Hashtbl.clear xobjects_done;
      Hashtbl.clear charprocs_done;
      Pdf.objiter
        (fun objnum _ ->
          match Pdf.lookup_obj pdf objnum with
            Pdf.Dictionary dict as d
              when
                Pdf.lookup_direct pdf "/Type" d = Some (Pdf.Name "/Page")
              ->
                let resources =
                  match lookup_inherited pdf "/Resources" d with
                    Some d -> d
                  | None -> Pdf.Dictionary []
                in
                let mediabox =
                  match lookup_inherited pdf "/MediaBox" d with
                  | Some x -> x
                  | None -> Pdf.Array [Pdf.Integer 0; Pdf.Integer 0; Pdf.Integer 612; Pdf.Integer 792]
                in
                  begin try
                    let content_streams =
                      match lookup "/Contents" dict with
                        Some (Pdf.Indirect i) ->
                          begin match Pdf.direct pdf (Pdf.Indirect i) with
                            Pdf.Array x -> x
                          | _ -> [Pdf.Indirect i]
                          end
                      | Some (Pdf.Array x) -> x
                      | _ -> raise Not_found
                    in
                      if
                        no_duplicates
                          content_stream_counts
                          (map (function Pdf.Indirect i -> i | _ -> assert false) content_streams)
                      then
                        let original_size =
                          sum (map (fun s -> stream_size (Pdf.direct pdf s)) content_streams)
                        in
                        let newstream =
                          Pdfops.stream_of_ops
                            (f pdf mediabox resources (parse_operators_restoring pdf resources content_streams))
                        in
                          (* To undo, put the old page dictionary back. *)
                          note newstream original_size (fun () -> Pdf.addobj_given_num pdf (objnum, d));
                          let newdict =
                            Pdf.add_dict_entry
                              d "/Contents" (Pdf.Indirect (Pdf.addobj pdf newstream))
                          in
                            Pdf.addobj_given_num pdf (objnum, newdict)
                  with
                    (* No /Contents, which is ok. *)
                    Not_found -> ()
                    (* Content we cannot parse, for example malformed, is left
                       as it is. Parsing restores the streams it decoded. *)
                  | e ->
                      Pdfe.log
                        (Printf.sprintf "Squeeze: leaving content of page object %i as it is (%s)\n"
                           objnum (Printexc.to_string e))
                  end;
                  (* Now process all xobjects related to this page, even if its
                     content streams are shared, and so not rewritten, or could
                     not be parsed. *)
                  begin match Pdf.lookup_direct pdf "/XObject" resources with
                    Some (Pdf.Dictionary xobjs) ->
                      iter
                        (function
                           (_, Pdf.Indirect i) -> process_form_xobject f_unknown note pdf i
                          | _ -> ())
                        xobjs
                  | _ -> ()
                  end
            | Pdf.Dictionary _ as d
                when
                  Pdf.lookup_direct pdf "/Type" d = Some (Pdf.Name "/Font")
                  && Pdf.lookup_direct pdf "/Subtype" d = Some (Pdf.Name "/Type3")
              ->
                process_type3_charprocs f_unknown note pdf d
            | _ -> ())
        pdf;
      compress_pending ()

(* Convert any UTF16BE strings which could be represented in PDFDocEncoding
   (i.e. have no high values in use) to PDFDocEncoding. Like
   Cpdfjson.preprocess_strings, we skip the trailer dictionary, since /ID may
   happen to begin with a UTF16BE BOM. *)
let rec simplify_strings_object = function
  | Pdf.Dictionary d -> Pdf.recurse_dict simplify_strings_object d
  | Pdf.Stream {contents = (Pdf.Dictionary dict, data)} ->
      Pdf.Stream {contents = (Pdf.recurse_dict simplify_strings_object dict, data)}
  | Pdf.Array a -> Pdf.recurse_array simplify_strings_object a
  | Pdf.String s -> Pdf.String (try Pdftext.simplify_utf16be s with _ -> s)
  | x -> x

let simplify_strings pdf =
  Pdf.objselfmap simplify_strings_object pdf

(* We run squeeze enough times for the number of objects to not change *)
let squeeze ?logto ~reprocess ~pagedata pdf =
  let log x =
    match logto with
      None -> print_string x; flush stdout
    | Some "nolog" -> ()
    | Some s ->
        let fh = open_out_gen [Open_wronly; Open_creat] 0o666 s in
          seek_out fh (out_channel_length fh);
          output_string fh x;
          close_out fh
  in
    try
      let n = ref (Pdf.objcard pdf) in
      log (Printf.sprintf "Beginning squeeze: %i objects\n" (Pdf.objcard pdf));
      simplify_strings pdf;
      while !n > (ignore (really_squeeze pdf); Pdf.objcard pdf) do
        n := Pdf.objcard pdf;
        log (Printf.sprintf "Squeezing... Down to %i objects\n" (Pdf.objcard pdf));
      done;
      if pagedata || reprocess then
        begin
          log (Printf.sprintf "Squeezing page data and xobjects\n");
          (* If compress fails on some unusual content, leave the operators as they are. *)
          let compress unknown_start pdf mediabox resources ops =
            try
              Cpdfcontent.compress ~unknown_start ~pdf ~mediabox:(Pdf.parse_rectangle pdf mediabox) ~resources ~ops ()
            with
              e -> Pdfe.log (Printf.sprintf "compress failed: %s\n" (Printexc.to_string e)); ops
          in
          let identity _ _ _ ops = ops in
            process_all_content_streams
              (if reprocess then compress false else identity)
              (if reprocess then compress true else identity)
              pdf
        end;
        log (Printf.sprintf "Recompressing document\n");
        ignore (recompress_pdf pdf);
        log (Printf.sprintf "Finished squeeze\n")
    with
      e ->
        raise
          (Pdf.PDFError
             (Printf.sprintf
                "Squeeze failed. No output written.\n Proximate error was:\n %s"
                (Printexc.to_string e)))
