open Pdfutil
open Pdfio
open Cpdferror

type encoding =
  | Raw
  | UTF8
  | Stripped

(* Just strip everything which isn't 7 bit ASCII *)
let crude_de_unicode s =
  implode (map char_of_int (lose (fun x -> x > 127) (Pdftext.codepoints_of_pdfdocstring s)))

let encode_output enc s =
  match enc with
  | Raw -> s
  | UTF8 -> Pdftext.utf8_of_pdfdocstring s
  | Stripped -> crude_de_unicode s

(* Set or replace metadata *)
let set_metadata_from_bytes keepversion data pdf =
  let metadata_stream =
    Pdf.Stream
      {contents =
        (Pdf.Dictionary
         ["/Length", Pdf.Integer (bytes_size data);
          "/Type", Pdf.Name "/Metadata";
          "/Subtype", Pdf.Name "/XML"],
         Pdf.Got data)}
  in
    let objnum = Pdf.addobj pdf metadata_stream in 
      let document_catalog =
        match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
        | Some s -> s
        | None -> error "Malformed PDF: No root."
      in
        let document_catalog' =
          Pdf.add_dict_entry document_catalog "/Metadata" (Pdf.Indirect objnum)
        in
          let rootnum = Pdf.addobj pdf document_catalog' in
            let trailerdict =
              Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect rootnum)
            in
            {pdf with
               Pdf.trailerdict = trailerdict;
               Pdf.root = rootnum;
               Pdf.minor =
                 if pdf.Pdf.major > 1 || keepversion then pdf.Pdf.minor else max 4 pdf.Pdf.minor}

let set_metadata keepversion filename pdf =
  set_metadata_from_bytes keepversion (bytes_of_string (contents_of_file filename)) pdf

(* Remove metadata *)
let remove_metadata pdf =
  match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
  | None -> error "malformed file" 
  | Some root ->
      let root' = Pdf.remove_dict_entry root "/Metadata" in
        let rootnum = Pdf.addobj pdf root' in
          {pdf with
             Pdf.trailerdict =
               Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect rootnum);
             Pdf.root =
               rootnum}

(* Remove any object with /Type /Metadata *)
let remove_all_metadata pdf =
  let pdf = remove_metadata pdf in
    let toremove = ref [] in
    Pdf.objiter (fun objnum obj -> match Pdf.lookup_direct pdf "/Type" obj with Some (Pdf.Name "/Metadata") -> toremove =| objnum | _ -> ()) pdf;
    iter (Pdf.removeobj pdf) !toremove;
    pdf

(* Print metadata *)
let get_metadata pdf =
  match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
  | None -> error "malformed file"
  | Some root ->
      match Pdf.lookup_direct pdf "/Metadata" root with
      | Some ((Pdf.Stream _) as s) ->
          Pdfcodec.decode_pdfstream pdf s;
          begin match s with
          | Pdf.Stream {contents = (_, Pdf.Got data)} -> Some data 
          | _ -> assert false
          end
      | _ -> None

let print_metadata pdf =
  match get_metadata pdf with
    None -> ()
  | Some data ->
      for x = 0 to bytes_size data - 1 do
        Printf.printf "%c" (char_of_int (bget data x))
      done

(* We output directory/main.xml for the main metadata, and directory
   obj<objnum>.xml for the rest. So, we need to distinguish the main one by
   object number first. *)
let extract_all_metadata pdf directory =
  let write_metadata_file prefix addobj objnum =
    let filename = Filename.concat directory (prefix ^ (if addobj then string_of_int objnum else "") ^ ".xml") in
    let data =
      match Pdf.lookup_obj pdf objnum with
      | (Pdf.Stream _) as s ->
          Pdfcodec.decode_pdfstream pdf s;
          begin match s with
          | Pdf.Stream {contents = (_, Pdf.Got data)} -> string_of_bytes data 
          | _ -> assert false
          end
      | _ -> ""
    in
      contents_to_file ~filename data
  in
  let metadata_objnum =
    match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
    | Some (Pdf.Dictionary root) ->
        begin match lookup "/Metadata" root with
        | Some (Pdf.Indirect i) -> Some i
        | _ -> None
        end
    | _ -> error "malformed file"
  in
  let to_extract = ref [] in
    Pdf.objiter (fun objnum obj -> match Pdf.lookup_direct pdf "/Type" obj with Some (Pdf.Name "/Metadata") -> to_extract =| objnum | _ -> ()) pdf;
  let to_extract =
    match metadata_objnum with
    | None -> !to_extract
    | Some i -> lose (eq i) !to_extract
  in
    begin match metadata_objnum with
    | Some i -> write_metadata_file "main" false i
    | None -> ()
    end;
    iter (fun i -> write_metadata_file "obj" true i) to_extract

let get_info raw pdf =
  let infodict =
    match Pdf.lookup_direct pdf "/Info" pdf.Pdf.trailerdict with
    | Some infodict -> infodict
    | _ -> Pdf.Dictionary []
  in
    let getstring name =
      match Pdf.lookup_direct pdf name infodict with
      | Some (Pdf.String s) ->
          if raw then s else crude_de_unicode s
      | Some (Pdf.Boolean false) -> "False"
      | Some (Pdf.Boolean true) -> "True"
      | _ -> if name = "/Trapped" then "False" else ""
    in
      getstring
       
let get_info_utf8 pdf =
  let infodict =
    match Pdf.lookup_direct pdf "/Info" pdf.Pdf.trailerdict with
    | Some infodict -> infodict
    | _ -> Pdf.Dictionary []
  in
    (function name ->
      match Pdf.lookup_direct pdf name infodict with
      | Some (Pdf.String s) -> Pdftext.utf8_of_pdfdocstring s
      | Some (Pdf.Boolean false) -> "False"
      | Some (Pdf.Boolean true) -> "True"
      | _ -> if name = "/Trapped" then "False" else "")

let getstring encoding pdf =
  match encoding with
  | Raw -> get_info true pdf
  | Stripped -> get_info false pdf
  | UTF8 -> get_info_utf8 pdf

let get_catalog_item name pdf =
  match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
  | Some catalog ->
      begin match Pdf.lookup_direct pdf name catalog with
      | Some (Pdf.Name x) when x <> "" -> implode (tl (explode x))
      | Some (Pdf.Dictionary _) -> "True"
      | _ -> ""
      end
  | _ -> ""

let get_viewer_pref_item name pdf =
  match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
  | Some catalog ->
      begin match Pdf.lookup_direct pdf "/ViewerPreferences" catalog with
      | Some d ->
          begin match Pdf.lookup_direct pdf name d with
          | Some (Pdf.Name x) when x <> "" -> implode (tl (explode x))
          | Some (Pdf.Boolean b) -> string_of_bool b
          | _ -> ""
          end
      | None -> ""
      end
  | _ -> ""

let get_markinfo_item name pdf =
  match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
  | Some catalog ->
      begin match Pdf.lookup_direct pdf "/MarkInfo" catalog with
      | Some d ->
          begin match Pdf.lookup_direct pdf name d with
          | Some (Pdf.Boolean b) -> b
          | _ -> false
          end
      | None -> false
      end
  | _ -> false

(* We fetch the open action, which is either:
  1. A destination in array form. Change to a page number;
  2. A /GoTo action with a /D destination - return the destination with number changed;
  3. Something else - return the whole thing with no changes;
  4. Not there - return `Null. *)
let get_open_action pdf =
  let rewrite_page a =
    match a with
    | Pdf.Array (Pdf.Indirect i::more) as x->
        begin match position_1 i (Pdf.page_reference_numbers pdf) with
        | Some i' -> Pdf.Array (Pdf.Integer i'::more)
        | None -> x
        end
    | x -> x
  in
  let convert = Cpdfjson.json_of_object ~utf8:true pdf (fun _ -> ()) ~no_stream_data:true ~parse_content:false in
    match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/OpenAction"] with
    | Some (Pdf.Array a) -> convert (rewrite_page (Pdf.Array a))
    | Some (Pdf.Dictionary d) ->
        begin match Pdf.lookup_direct pdf "/D" (Pdf.Dictionary d) with
        | Some (Pdf.Array a) -> convert (rewrite_page (Pdf.Array a))
        | _ -> convert (Pdf.Dictionary d)
        end
    | Some x -> convert x
    | None -> `Null

let get_open_action_string pdf =
  match get_open_action pdf with
  | `Null -> ""
  | j -> Pdfwrite.string_of_pdf (Cpdfjson.object_of_json j)

let is_xfa pdf =
  Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/AcroForm"; "/XFA"] <> None

let output_info ?(json=ref [("none", `Null)]) encoding unit pdf =
  let ugetnum pdf o =
    let n = Pdf.getnum pdf o in
      match unit with
      | Pdfunits.PdfPoint -> n
      | Pdfunits.Inch -> Pdfunits.inches n Pdfunits.PdfPoint
      | Pdfunits.Centimetre -> Pdfunits.centimetres n Pdfunits.PdfPoint
      | Pdfunits.Millimetre -> Pdfunits.millimetres n Pdfunits.PdfPoint
  in
  let notjson = !json = [("none", `Null)] in
  let getstring = getstring encoding pdf in
  let pages = Pdfpage.pages_of_pagetree pdf in
  let mediaboxes = map (fun page -> page.Pdfpage.mediabox) pages in
  let trimboxes = map (fun page -> Pdf.lookup_direct pdf "/TrimBox" page.Pdfpage.rest) pages in
  let artboxes = map (fun page -> Pdf.lookup_direct pdf "/ArtBox" page.Pdfpage.rest) pages in
  let cropboxes = map (fun page -> Pdf.lookup_direct pdf "/CropBox" page.Pdfpage.rest) pages in
  let bleedboxes = map (fun page -> Pdf.lookup_direct pdf "/BleedBox" page.Pdfpage.rest) pages in
    if notjson then Printf.printf "Version: %i.%i\n" pdf.Pdf.major pdf.Pdf.minor;
    json =| ("Version", `List [`Int pdf.Pdf.major; `Int pdf.Pdf.minor]);
    if notjson then Printf.printf "Pages: %i\n" (Pdfpage.endpage pdf);
    json =| ("Pages", `Int (Pdfpage.endpage pdf));
    if notjson then Printf.printf "Title: %s\n" (getstring "/Title");
    json =| ("Title", if getstring "/Title" = "" then `Null else `String (getstring "/Title"));
    if notjson then Printf.printf "Author: %s\n" (getstring "/Author");
    json =| ("Author", if getstring "/Author" = "" then `Null else `String (getstring "/Author"));
    if notjson then Printf.printf "Subject: %s\n" (getstring "/Subject");
    json =| ("Subject", if getstring "/Subject" = "" then `Null else `String (getstring "/Subject"));
    if notjson then Printf.printf "Keywords: %s\n" (getstring "/Keywords");
    json =| ("Keywords", if getstring "/Keywords" = "" then `Null else `String (getstring "/Keywords"));
    if notjson then  Printf.printf "Creator: %s\n" (getstring "/Creator");
    json =| ("Creator", if getstring "/Creator" = "" then `Null else `String (getstring "/Creator"));
    if notjson then Printf.printf "Producer: %s\n" (getstring "/Producer");
    json =| ("Producer", if getstring "/Producer" = "" then `Null else `String (getstring "/Producer"));
    if notjson then Printf.printf "Created: %s\n" (getstring "/CreationDate");
    json =| ("Created", if getstring "/CreationDate" = "" then `Null else `String (getstring "/CreationDate"));
    if notjson then Printf.printf "Modified: %s\n" (getstring "/ModDate");
    json =| ("Modified", if getstring "/ModDate" = "" then `Null else `String (getstring "/ModDate"));
    if notjson then Printf.printf "Trapped: %s\n" (getstring "/Trapped");
    json =| ("Trapped", `Bool (bool_of_string (String.lowercase_ascii (getstring "/Trapped"))));
    if notjson then Printf.printf "PageMode: %s\n" (get_catalog_item "/PageMode" pdf);
    json =| ("PageMode", match (get_catalog_item "/PageMode" pdf) with "" -> `Null | x -> `String x);
    if notjson then Printf.printf "PageLayout: %s\n" (get_catalog_item "/PageLayout" pdf);
    json =| ("PageLayout", match (get_catalog_item "/PageLayout" pdf) with "" -> `Null | x -> `String x);
    if notjson then Printf.printf "OpenAction: %s\n" (get_open_action_string pdf);
    json =| ("OpenAction", get_open_action pdf);
    if notjson then Printf.printf "HideToolbar: %s\n" (get_viewer_pref_item "/HideToolbar" pdf);
    json =| ("HideToolbar", match get_viewer_pref_item "/HideToolbar" pdf with "" -> `Null | s -> `Bool (bool_of_string s));
    if notjson then Printf.printf "HideMenubar: %s\n" (get_viewer_pref_item "/HideMenubar" pdf);
    json =| ("HideMenubar", match get_viewer_pref_item "/HideMenubar" pdf with "" -> `Null | s -> `Bool (bool_of_string s));
    if notjson then Printf.printf "HideWindowUI: %s\n" (get_viewer_pref_item "/HideWindowUI" pdf);
    json =| ("HideWindowUI", match get_viewer_pref_item "/HideWindowUI" pdf with "" -> `Null | s -> `Bool (bool_of_string s));
    if notjson then Printf.printf "FitWindow: %s\n" (get_viewer_pref_item "/FitWindow" pdf);
    json =| ("FitWindow", match get_viewer_pref_item "/FitWindow" pdf with "" -> `Null | s -> `Bool (bool_of_string s));
    if notjson then Printf.printf "CenterWindow: %s\n" (get_viewer_pref_item "/CenterWindow" pdf);
    json =| ("CenterWindow", match get_viewer_pref_item "/CenterWindow" pdf with "" -> `Null | s -> `Bool (bool_of_string s));
    if notjson then Printf.printf "DisplayDocTitle: %s\n" (get_viewer_pref_item "/DisplayDocTitle" pdf);
    json =| ("DisplayDocTitle", match get_viewer_pref_item "/DisplayDocTitle" pdf with "" -> `Null | s -> `Bool (bool_of_string s));
    if notjson then Printf.printf "NonFullScreenPageMode: %s\n" (get_viewer_pref_item "/NonFullScreenPageMode" pdf);
    json =| ("NonFullPageScreenMode", match (get_viewer_pref_item "/NonFullPageScreenMode" pdf) with "" -> `Null | x -> `String x);
    if notjson then Printf.printf "AcroForm: %s\n" (match get_catalog_item "/AcroForm" pdf with "" -> "False" | x -> x);
    json =| ("AcroForm", match (get_catalog_item "/AcroForm" pdf) with "" -> `Bool false | x -> `Bool true);
    if notjson then Printf.printf "XFA: %s\n" (if is_xfa pdf then "True" else "False");
    json =| ("XFA", `Bool (is_xfa pdf));
    if notjson then Printf.printf "Marked: %s\n" (match get_markinfo_item "/Marked" pdf with true -> "True" | _ -> "False");
    json =| ("Marked", `Bool (get_markinfo_item "/Marked" pdf));
    if notjson then Printf.printf "UserProperties: %s\n" (match get_markinfo_item "/UserProperties" pdf with true -> "True" | _ -> "False");
    json =| ("UserProperties", `Bool (get_markinfo_item "/UserProperties" pdf));
    if notjson then Printf.printf "Suspects: %s\n" (match get_markinfo_item "/Suspects" pdf with true -> "True" | _ -> "False");
    json =| ("Suspects", `Bool (get_markinfo_item "/Suspects" pdf));
    if notjson then
      begin
        Printf.printf "MediaBox: ";
        begin if length (setify mediaboxes) = 1 then
          match hd mediaboxes with
          | Pdf.Array [a; b; c; d] -> Printf.printf "%f %f %f %f\n" (ugetnum pdf a) (ugetnum pdf b) (ugetnum pdf c) (ugetnum pdf d)
          | _ -> Printf.printf "\n"
        else
          Printf.printf "various\n"
        end;
        let printbox boxes s =
          Printf.printf s;
          Printf.printf ": ";
          if length (setify boxes) = 1 then
            begin
              match hd boxes with
              | Some (Pdf.Array [a; b; c; d]) -> Printf.printf "%f %f %f %f\n" (ugetnum pdf a) (ugetnum pdf b) (ugetnum pdf c) (ugetnum pdf d)
              | _ -> Printf.printf "\n"
            end
          else
            Printf.printf "various\n"
        in
          printbox cropboxes "CropBox";
          printbox bleedboxes "BleedBox";
          printbox trimboxes "TrimBox";
          printbox artboxes "ArtBox"
      end
   else
     begin
       let mediabox =
         if length (setify mediaboxes) = 1 then
           match hd mediaboxes with
           | Pdf.Array [a; b; c; d] -> 
               `List [`Float (ugetnum pdf a); `Float (ugetnum pdf b); `Float (ugetnum pdf c); `Float (ugetnum pdf d)]
           | _ -> `Null
         else
           `String "various"
       in
       let jsonbox boxes =
         if length (setify boxes) = 1 then
           match hd boxes with
           | Some (Pdf.Array [a; b; c; d]) ->
               `List [`Float (ugetnum pdf a); `Float (ugetnum pdf b); `Float (ugetnum pdf c); `Float (ugetnum pdf d)]
           | _ -> `Null
         else
           `String "various"
       in
         json =| ("MediaBox", mediabox);
         json =| ("CropBox", jsonbox cropboxes);
         json =| ("BleedBox", jsonbox bleedboxes);
         json =| ("TrimBox", jsonbox trimboxes);
         json =| ("ArtBox", jsonbox artboxes);
     end

type xmltree =
    E of Cpdfxmlm.tag * xmltree list
  | D of string

let xmltree_of_bytes b =
  let i = Cpdfxmlm.make_input ~strip:true (`String (0, string_of_bytes b)) in
    let el tag childs = E (tag, childs)
    and data d = D d in
      Cpdfxmlm.input_doc_tree ~el ~data i

let xpacket_begin = "<?xpacket begin='' id='W5M0MpCehiHzreSzNTczkc9d'?>\n"
let xpacket_end = "\n<?xpacket end='r'?>"

let bytes_of_xmltree t =
  let buf = Buffer.create 1024 in
  let o = Cpdfxmlm.make_output ~indent:None (`Buffer buf) in
  let frag = function
      E (tag, childs) -> `El (tag, childs)
    | D d -> `Data d
  in
    Cpdfxmlm.output_doc_tree frag o t;
    (* Delete the ?xml declaration, per XMP spec. The parser drops the xpacket
       wrapper, so we add it. *)
    let s = Buffer.contents buf in
      bytes_of_string
        (xpacket_begin ^ String.sub s 39 (String.length s - 39) ^ xpacket_end)

let rec string_of_xmltree = function
   D d ->
     Printf.sprintf "D {%s}" d
 | E (tag, trees) ->
     Printf.sprintf "E (%s, %s)"
       (string_of_tag tag)
       (string_of_xmltrees trees)

and string_of_tag ((n, n'), attributes) =
  Printf.sprintf
    "NAME |%s| |%s|, ATTRIBUTES {%s}" n n'
    (string_of_attributes attributes)

and string_of_attribute ((n, n'), str) =
  Printf.sprintf "ATTRNAME |%s| |%s|, STR {%s}" n n' str

and string_of_attributes attrs =
  fold_left
    (fun a b -> a ^ " " ^ b) "" (map string_of_attribute attrs)

and string_of_xmltrees trees =
  fold_left
    (fun a b -> a ^ " " ^ b) "" (map string_of_xmltree trees)

let adobe = "http://ns.adobe.com/pdf/1.3/"
let xmp = "http://ns.adobe.com/xap/1.0/"
let dc = "http://purl.org/dc/elements/1.1/"
let rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
let pdfaid = "http://www.aiim.org/pdfa/ns/id/"
let pdfaid_wrong_iso19005_1 = "http://www.aiim.org/pdfa/ns/id"
let pdfaid_wrong_acrobat_707 = "http://www.aiim.org/pdfa/ns/id.html"
let pdfxid = "http://www.npes.org/pdfx/ns/id/"
let pdfe = "http://www.aiim.org/pdfe/ns/id/"
let pdfuaid = "http://www.aiim.org/pdfua/ns/id/"
let pdfvtid = "http://www.npes.org/pdfvt/ns/id/"

let combine_with_commas strs =
  String.trim
    (fold_left (fun x y -> x ^ (if x <> "" then ", " else "") ^ y) "" strs)

(* Collect all <li> elements inside a seq, bag, or alt. Combine with commas. If
none found, return empty string instead. *)
let collect_list_items = function
   E (((n, n'), _), elts) when
     n = rdf && (n' = "Alt" || n' = "Seq" || n' = "Bag")
   ->
     combine_with_commas
       (option_map
         (function
             E (((n, n'), _), [D d]) when n = rdf && n' = "li" ->
               Some d
           | _ -> None)
         elts)
 | _ -> ""

let collect_list_items_all all =
  match keep (function E _ -> true | _ -> false) all with
    h::_ -> Some (collect_list_items h)
  | [] -> None

let rec get_data_for namespace name = function
   D _ -> None
 | E (((_, _), attrs), []) ->
     begin match
       option_map
         (function
            ((n, n'), str) when n = namespace && n' = name -> Some str
          | _ -> None)
         attrs
     with
     | h::_ -> Some h
     | [] -> None
     end
 | E (((n, n'), _), [D d]) when n = namespace && n' = name ->
     Some d
 | E (((n, n'), _), e) when n = namespace && n' = name ->
     collect_list_items_all e
 | E ((_, attrs), l) ->
     (* The value may be an attribute of an element which also has children,
        e.g. an rdf:Description with pdfuaid:part="1" which also contains
        dc:title. *)
     match
       option_map
         (function ((n, n'), str) when n = namespace && n' = name -> Some str | _ -> None)
         attrs
     with
     | h::_ -> Some h
     | [] ->
         match option_map (get_data_for namespace name) l with
           x :: _ -> Some x
         | _ -> None

(* PDF/A: <pdfaid:part>2</pdfaid:part> <pdfaid:conformance>B</pdfaid:conformance> or pdfaid:part="2" pdfaid:conformance="B"
   PDF/E: <pdfe:ISO_PDFEVersion>PDF/E-1</pdfe:ISO_PDFEVersion>
   PDF/VT: <pdfvtid:GTS_PDFVTVersion>PDF/VT-1</pdfvtid:GTS_PDFVTVersion>
   PDF/UA: <pdfuaid:part>1</pdfuaid:part>
   PDF/X: <pdfxid:GTS_PDFXVersion>PDF/X-4</pdfxid:GTS_PDFXVersion> (Fallback DID /GTS_PDFXVersion) *)
let determine_subformats pdf =
  let formats = ref [] in
  let fallback_pdfx () =
    match Pdf.lookup_direct pdf "/Info" pdf.Pdf.trailerdict with
    | Some d ->
        begin match Pdf.lookup_direct pdf "/GTS_PDFXVersion" d with
        | Some (Pdf.String s) -> formats =| s
        | _ -> ()
        end
    | None -> ()
  in
    match get_metadata pdf with
    | None ->
        fallback_pdfx ();
        !formats
    | Some metadata ->
        let _, tree = xmltree_of_bytes metadata in
          (* PDF/E *)
          begin match get_data_for pdfe "ISO_PDFEVersion" tree with
          | Some s -> formats =| s
          | None -> ()
          end;
          (* PDF/UA *)
          begin match get_data_for pdfuaid "part" tree with
          | Some s -> formats =| "PDF/UA-" ^ s
          | None -> ()
          end;
          (* PDF/A *)
          begin match
            get_data_for pdfaid "part" tree,
            get_data_for pdfaid_wrong_acrobat_707 "part" tree,
            get_data_for pdfaid_wrong_iso19005_1 "part" tree
          with
          | (Some part, _, _) | (_, Some part, _) | (_, _, Some part) ->
              let conformance =
                match
                  get_data_for pdfaid "conformance" tree,
                  get_data_for pdfaid_wrong_acrobat_707 "conformance" tree,
                  get_data_for pdfaid_wrong_iso19005_1 "conformance" tree
                with
                | (Some s, _, _) | (_, Some s, _) | (_, _, Some s) -> String.lowercase_ascii s
                | _ -> ""
              in
                formats =| "PDF/A-" ^ part ^ conformance
          | _ -> ()
          end;
          (* PDF/X *)
          begin match get_data_for pdfxid "GTS_PDFXVersion" tree with
          | Some s -> formats =| s
          | None -> fallback_pdfx ()
          end;
          (* PDF/VT *)
          begin match get_data_for pdfvtid "GTS_PDFVTVersion" tree with
          | Some s -> formats =| s
          | None -> ()
          end;
          !formats

let language pdf =
  match Pdf.lookup_chain pdf pdf.Pdf.trailerdict ["/Root"; "/Lang"] with
  | Some (Pdf.String x) -> Some x
  | _ -> None

let set_language pdf s =
  Pdf.replace_chain pdf ["/Root"; "/Lang"] (Pdf.String s)

let output_xmp_info ?(json=ref [("none", `Null)]) encoding unit pdf =
  let notjson = !json = [("none", `Null)] in
  let print_out tree title namespace name =
    match get_data_for namespace name tree with
      None -> ()
    | Some data ->
        if notjson then
          begin
            Printf.printf "%s: " title;
            print_endline data
          end
        else
          json =| (title, `String data)
  in
    if notjson
      then Printf.printf "Subformats: %s\n" (combine_with_commas (determine_subformats pdf))
      else json =| ("Subformats", `List (map (fun x -> `String x) (determine_subformats pdf)));
    if notjson
      then Printf.printf "Language: %s\n" (match language pdf with None -> "" | Some x -> "\"" ^ x ^ "\"")
      else json =| ("Language", match language pdf with None -> `Null | Some x -> `String x);
    match get_metadata pdf with
      None -> ()
    | Some metadata ->
        try
          let dtd, tree = xmltree_of_bytes metadata in
            print_out tree "XMP pdf:Keywords" adobe "Keywords";
            print_out tree "XMP pdf:Producer" adobe "Producer";
            print_out tree "XMP pdf:Trapped" adobe "Trapped";
            print_out tree "XMP pdf:Title" adobe "Title";
            print_out tree "XMP pdf:Creator" adobe "Creator";
            print_out tree "XMP pdf:Subject" adobe "Subject";
            print_out tree "XMP pdf:Author" adobe "Author";
            print_out tree "XMP pdf:CreationDate" adobe "CreationDate";
            print_out tree "XMP pdf:ModDate" adobe "ModDate";
            print_out tree "XMP xmp:CreateDate" xmp "CreateDate";
            print_out tree "XMP xmp:CreatorTool" xmp "CreatorTool";
            print_out tree "XMP xmp:MetadataDate" xmp "MetadataDate";
            print_out tree "XMP xmp:ModifyDate" xmp "ModifyDate";
            print_out tree "XMP dc:title" dc "title";
            print_out tree "XMP dc:creator" dc "creator";
            print_out tree "XMP dc:subject" dc "subject";
            print_out tree "XMP dc:description" dc "description";
            print_out tree "PDF/UA pdfuaid:amd" pdfuaid "amd";
            print_out tree "PDF/UA pdfuaid:corr" pdfuaid "corr"
        with
          _ -> ()

(* Get XMP info equivalent of an old metadata field *)
let check = function
  "/Title" -> [(adobe, "Title"); (dc, "title")]
| "/Author" -> [(adobe, "Author"); (dc, "creator")]
| "/Subject" -> [(adobe, "Subject"); (dc, "description")]
| "/Keywords" -> [(adobe, "Keywords")]
| "/Creator" -> [(adobe, "Creator"); (xmp, "CreatorTool")]
| "/Producer" -> [(adobe, "Producer")]
| "/CreationDate" -> [(adobe, "CreationDate"); (xmp, "CreateDate")]
| "/ModDate" -> [(adobe, "ModDate"); (xmp, "ModifyDate")]
| _ -> failwith "Cpdf.check_name not known"

let get_xmp_info pdf name =
  let tocheck = check name in
  match get_metadata pdf with
    None -> ""
  | Some metadata ->
      try
        let _, tree = xmltree_of_bytes metadata in
          let results = map (fun (kind, key) -> match get_data_for kind key tree with Some x -> x | None -> "") tocheck in
            match lose (eq "") results with
             x::_ -> x
           | [] -> ""
      with
        _ -> ""

(* Control characters other than tab, newline and carriage return may not appear
   in XML, even escaped. *)
let remove_xml_control_characters s =
  implode (lose (fun c -> c < ' ' && c <> '\t' && c <> '\n' && c <> '\r') (explode s))

let xml_escape s =
  string_replace_all ">" "&gt;"
    (string_replace_all "<" "&lt;"
      (string_replace_all "&" "&amp;" (remove_xml_control_characters s)))

(* The content of an XMP property. Some Dublin Core ones must be arrays. *)
let xmp_property_content field value =
  let array kind attrs =
    [E (((rdf, kind), []), [E (((rdf, "li"), attrs), [D value])])]
  in
    if field = (dc, "title") || field = (dc, "description") then
      array "Alt" [((Cpdfxmlm.ns_xml, "lang"), "x-default")]
    else if field = (dc, "creator") then
      array "Seq" []
    else
      [D value]

(* Apply a function to each top-level rdf:Description. We do not look deeper,
   since the same properties may be used there to describe something else, such
   as the ingredients from which the document was made. *)
let rec map_rdf_descriptions f = function
  | D d -> D d
  | E ((name, _) as tag, ts) when name = (rdf, "RDF") ->
      E (tag, map (function E ((n, _), _) as t when n = (rdf, "Description") -> f t | t -> t) ts)
  | E (tag, ts) -> E (tag, map (map_rdf_descriptions f) ts)

(* Add an rdf:Description to an XMP tree *)
let insert_as_rdf_description fragment tree =
  let found = ref false in
  let rec insert = function
    | E ((name, _) as tag, ts) when name = (rdf, "RDF") ->
        found := true;
        E (tag, fragment::ts)
    | E (tag, ts) -> E (tag, map insert ts)
    | D d -> D d
  in
    let tree = insert tree in
      if !found then tree else error "insert_as_rdf_description: could not find insertion point."

(* Set an XMP property, whether it is given as an element or as an attribute of
   the rdf:Description. If it is absent and [create] is set, add it. Also returns
   whether the property was set. *)
let set_xmp_property ~create field value tree =
  let value = remove_xml_control_characters value in
  let found = ref false in
  let about = ref None in
  let set_attribute (name, v) =
    if name = field then (found := true; (name, value)) else (name, v)
  in
  let set_element = function
    | E ((name, attrs), _) when name = field ->
        found := true;
        (* Drop, for example, rdf:parseType, which described the old content. *)
        E ((name, lose (fun ((ns, _), _) -> ns = rdf) attrs), xmp_property_content field value)
    | t -> t
  in
  let set_description = function
    | E ((name, attrs), ts) ->
        iter
          (fun (n, v) ->
             if !about = None && (n = (rdf, "about") || n = ("", "about")) then about := Some v)
          attrs;
        E ((name, map set_attribute attrs), map set_element ts)
    | t -> t
  in
    let tree = map_rdf_descriptions set_description tree in
      if !found || not create then (tree, !found) else
        let ns = fst field in
        let prefix = if ns = adobe then "pdf" else if ns = dc then "dc" else "xmp" in
        (* Every rdf:about in an XMP packet must be the same. *)
        let about = match !about with Some a -> a | None -> "" in
          (insert_as_rdf_description
             (E (((rdf, "Description"), [((rdf, "about"), about); ((Cpdfxmlm.ns_xmlns, prefix), ns)]),
                 [E ((field, []), xmp_property_content field value)]))
             tree,
           true)

(* Remove an XMP property, whether given as an element or an attribute *)
let remove_xmp_property field =
  map_rdf_descriptions
    (function
     | E ((name, attrs), ts) ->
         E ((name, lose (fun (n, _) -> n = field) attrs),
            lose (function E ((n, _), _) -> n = field | D _ -> false) ts)
     | t -> t)

(* Set several XMP properties to the same value. Each is given with a boolean
   saying whether to create it if absent. If [date] is given, and any property was
   set, xmp:MetadataDate is set to it, and those in [remove] are removed. *)
let set_xmp_properties ?date ?(remove=[]) changes value xmldata =
  let dtd, tree = xmltree_of_bytes xmldata in
  let tree, set =
    fold_left
      (fun (tree, set) (field, create) ->
         let tree, set' = set_xmp_property ~create field value tree in
           (tree, set || set'))
      (tree, false)
      changes
  in
  let tree = if set then fold_left (fun t f -> remove_xmp_property f t) tree remove else tree in
  let tree =
    match date with
    | Some d when set -> fst (set_xmp_property ~create:true (xmp, "MetadataDate") d tree)
    | _ -> tree
  in
    bytes_of_xmltree (dtd, tree)

(* We must parse the date to get its components, then use strftime to build the
 * new string in XMP format *)

type date =
  {mutable year : int;
   mutable month : int; (* 1 - 12 *)
   mutable day : int; (* 1 - 31 *)
   mutable hour : int; (* 0 - 23 *)
   mutable minute : int; (* 0 - 59 *)
   mutable second : int; (* 0 - 59 *)
   mutable ut_relationship : int; (* -1, 0, +1 *)
   mutable offset_hours : int; (* 0 - 59 *)
   mutable offset_minutes : int (* 0 - 59 *)}

let default_date () =
  {year = 0;
   month = 1;
   day = 1;
   hour = 0;
   minute = 0;
   second = 0;
   ut_relationship = 0;
   offset_hours = 0;
   offset_minutes = 0}

(* XMP date format is YYYY-MM-DDThh:mm:ssTZD *)
let make_xmp_date_from_components d =
  let tzd =
    if d.ut_relationship = 0 && d.offset_hours = 0 && d.offset_minutes = 0 then "Z" else
    (if d.ut_relationship >=0 then "+" else "-") ^
    Printf.sprintf "%02i" d.offset_hours ^
    ":" ^
    Printf.sprintf "%02i" d.offset_minutes
  in 
    Cpdfstrftime.strftime
      ~time:{Cpdfstrftime._tm_sec = d.second;
             Cpdfstrftime._tm_min = d.minute;
             Cpdfstrftime._tm_hour = d.hour;
             Cpdfstrftime._tm_mday = d.day;
             Cpdfstrftime._tm_mon = d.month - 1;
             Cpdfstrftime._tm_year = d.year - 1900;
             Cpdfstrftime._tm_wday = 0;
             Cpdfstrftime._tm_yday = 0;
             Cpdfstrftime._tm_isdst = false}
      "%Y-%m-%dT%H:%M:%S"
  ^
    tzd

let xmp_date date =
  let d = default_date () in
  try
    match explode date with
      'D'::':'::r ->
        begin match r with
          y1::y2::y3::y4::r ->
            d.year <- int_of_string (implode [y1; y2; y3; y4]);
            begin match r with
              m1::m2::r ->
                d.month <- int_of_string (implode [m1; m2]);
                begin match r with
                  d1::d2::r ->
                  d.day <- int_of_string (implode [d1; d2]);
                  begin match r with
                    h1::h2::r ->
                    d.hour <- int_of_string (implode [h1; h2]);
                    begin match r with
                      m1::m2::r ->
                      d.minute <- int_of_string (implode [m1; m2]);
                      begin match r with
                       s1::s2::r ->
                       d.second <- int_of_string (implode [s1; s2]);
                         begin match r with
                           o::r ->
                           d.ut_relationship <-
                             if o = '+' then 1 else
                             if o = '-' then -1 else
                             0;
                           begin match r with
                             h1::h2::'\''::r ->
                             d.offset_hours <- int_of_string (implode [h1; h2]);
                             begin match r with
                               m1::m2::_ ->
                               d.offset_minutes <- int_of_string (implode [m1; m2]);
                               raise Exit
                             | _ -> raise Exit
                             end
                           | _ -> raise Exit
                           end
                         | _ -> raise Exit
                         end
                      | _ -> raise Exit
                      end
                    | _ -> raise Exit
                    end
                  | _ -> raise Exit
                  end
                | _ -> raise Exit
                end
            | _ -> raise Exit  
            end
        | _ ->
          Pdfe.log (Printf.sprintf "xmp_date: Malformed date string (no year): %s\n" date);
          make_xmp_date_from_components d
        end
    | _ ->
        Pdfe.log (Printf.sprintf "xmp_date: Malformed date string (no prefix): %s\n" date);
        make_xmp_date_from_components d
  with
    Exit -> make_xmp_date_from_components d

(* We use UTC, marked as such, so that the date is exact when converted to XMP,
   and does not reveal the time zone. *)
let expand_date = function
  | "now" ->
      begin match Sys.getenv_opt "CPDF_REPRODUCIBLE_DATES" with
      | Some "true" -> Cpdfstrftime.strftime ~time:Cpdfstrftime.dummy "D:%Y%m%d%H%M%S" 
      | _ -> Cpdfstrftime.strftime ~time:(Cpdfstrftime.current_time_utc ()) "D:%Y%m%d%H%M%SZ"
      end
  | x -> x

(* Copy an /ID from one file to another *)
let copy_id keepversion copyfrom copyto =
  match Pdf.lookup_direct copyfrom "/ID" copyfrom.Pdf.trailerdict with
  | None -> copyto
  | Some id ->
      copyto.Pdf.trailerdict <-
        Pdf.add_dict_entry copyto.Pdf.trailerdict "/ID" id;
      copyto.Pdf.minor <-
        if copyto.Pdf.major > 1 || keepversion then copyto.Pdf.minor else max copyto.Pdf.minor 1;
      copyto

(* Create XMP metadata from the /Info dictionary *)
let create_metadata ?(keepversion=false) pdf =
  let info = get_info_utf8 pdf in
  let text name = xml_escape (info name) in
  let date name = xmp_date (match info name with "" -> expand_date "now" | d -> d) in
  let creationdate = date "/CreationDate" in
  let moddate = date "/ModDate" in
  let title = text "/Title" in
  let author = text "/Author" in
  let subject = text "/Subject" in
  let creator = text "/Creator" in
  (* We do not write these when empty. *)
  let dc_creator =
    if author = "" then "" else Printf.sprintf
{|   <dc:creator>
   <rdf:Seq>
     <rdf:li>%s</rdf:li>
   </rdf:Seq>
   </dc:creator>
|} author
  in
  let dc_description =
    if subject = "" then "" else Printf.sprintf
{|   <dc:description>
   <rdf:Alt>
     <rdf:li xml:lang='x-default'>%s</rdf:li>
   </rdf:Alt>
   </dc:description>
|} subject
  in
  let xmp =
    Printf.sprintf
{|%s<x:xmpmeta xmlns:x="adobe:ns:meta/">

<rdf:RDF xmlns:rdf='http://www.w3.org/1999/02/22-rdf-syntax-ns#'
 xmlns:iX='http://ns.adobe.com/iX/1.0/'>

 <rdf:Description about=''
  xmlns='http://ns.adobe.com/pdf/1.3/'
  xmlns:pdf='http://ns.adobe.com/pdf/1.3/'>
  <pdf:CreationDate>%s</pdf:CreationDate>
  <pdf:ModDate>%s</pdf:ModDate>
  <pdf:Producer>%s</pdf:Producer>
  <pdf:Creator>%s</pdf:Creator>
  <pdf:Title>%s</pdf:Title>
  <pdf:Subject>%s</pdf:Subject>
  <pdf:Author>%s</pdf:Author>
  <pdf:Keywords>%s</pdf:Keywords>
  <pdf:Trapped>%s</pdf:Trapped>
 </rdf:Description>

 <rdf:Description about=''
  xmlns='http://ns.adobe.com/xap/1.0/'
  xmlns:xap='http://ns.adobe.com/xap/1.0/'>
   <xap:CreateDate>%s</xap:CreateDate>
   <xap:CreatorTool>%s</xap:CreatorTool>
   <xap:ModifyDate>%s</xap:ModifyDate>
   <xap:MetadataDate>%s</xap:MetadataDate>
 </rdf:Description>

 <rdf:Description about=''
  xmlns='http://purl.org/dc/elements/1.1/'
  xmlns:dc='http://purl.org/dc/elements/1.1/'>
   <dc:title>
   <rdf:Alt>
     <rdf:li xml:lang='x-default'>%s</rdf:li>
   </rdf:Alt>
   </dc:title>
%s%s </rdf:Description>

</rdf:RDF>

</x:xmpmeta>
%s|}
      xpacket_begin creationdate moddate (text "/Producer") creator title subject author
      (text "/Keywords") (text "/Trapped")
      creationdate creator moddate (xmp_date (expand_date "now"))
      title dc_creator dc_description xpacket_end
  in
    set_metadata_from_bytes keepversion (bytes_of_string xmp) pdf

(* The XMP properties equivalent to an /Info entry. We always update any which
   exist. Only the standard one, marked true, is created if absent: pdf:Title
   and similar are not in the XMP specification, but are found in the wild. *)
let xmp_properties_of_info = function
  | "/Title" -> [((adobe, "Title"), false); ((dc, "title"), true)]
  | "/Author" -> [((adobe, "Author"), false); ((dc, "creator"), true)]
  | "/Subject" -> [((adobe, "Subject"), false); ((dc, "description"), true)]
  | "/Keywords" -> [((adobe, "Keywords"), true)]
  | "/Creator" -> [((adobe, "Creator"), false); ((xmp, "CreatorTool"), true)]
  | "/Producer" -> [((adobe, "Producer"), true)]
  | "/CreationDate" -> [((adobe, "CreationDate"), false); ((xmp, "CreateDate"), true)]
  | "/ModDate" -> [((adobe, "ModDate"), false); ((xmp, "ModifyDate"), true)]
  | "/Trapped" -> [((adobe, "Trapped"), true)]
  | _ -> failwith "Unknown call to set_pdf_info"

(* Set an entry in the /Info dictionary, the XMP metadata, or both *)
let set_pdf_info
  ?(xmp_also=false) ?(xmp_just_set=false) ?(xmp_create=false) ?(keepversion=false)
  (key, value, version) pdf
=
  if not xmp_just_set then
    begin
      let infodict =
        match Pdf.lookup_direct pdf "/Info" pdf.Pdf.trailerdict with
        | Some d -> d
        | None -> Pdf.Dictionary []
      in
        let objnum = Pdf.addobj pdf (Pdf.add_dict_entry infodict key value) in
          pdf.Pdf.trailerdict <-
            Pdf.add_dict_entry pdf.Pdf.trailerdict "/Info" (Pdf.Indirect objnum);
          if pdf.Pdf.major = 1 then pdf.Pdf.minor <- max pdf.Pdf.minor version
    end;
  if not (xmp_also || xmp_just_set || xmp_create) then pdf else
    let pdf =
      if xmp_create && get_metadata pdf = None then create_metadata ~keepversion pdf else pdf
    in
      match get_metadata pdf with
      | None -> pdf
      | Some xmldata ->
          let str =
            match key, value with
            | ("/CreationDate" | "/ModDate"), Pdf.String s -> xmp_date s
            | _, Pdf.String s -> Pdftext.utf8_of_pdfdocstring s
            | _, Pdf.Boolean true -> "True"
            | _, Pdf.Boolean false -> "False"
            | _ -> failwith "set_pdf_info: not a string"
          in
          let changes =
            map (fun (field, create) -> (field, create && xmp_create)) (xmp_properties_of_info key)
          in
          (* Adobe Reader ignores the XMP metadata in favour of /Info if
             xmp:MetadataDate is absent or older than /ModDate. So, when they
             are to differ, we must update it. Otherwise we do not, since Reader
             may then show as blank any fields which are only in /Info. *)
          let date = if xmp_just_set then Some (xmp_date (expand_date "now")) else None in
          (* Adobe Reader shows the entries of dc:subject after those of
             pdf:Keywords, so the old keywords would remain. *)
          let remove = if key = "/Keywords" then [(dc, "subject")] else [] in
            set_metadata_from_bytes true (set_xmp_properties ?date ~remove changes str xmldata) pdf

(* Set the XMP metadata date, creating the field or all the metadata if absent *)
let set_metadata_date ?(keepversion=false) pdf date =
  let pdf = if get_metadata pdf = None then create_metadata ~keepversion pdf else pdf in
    match get_metadata pdf with
    | None -> pdf
    | Some xmldata ->
        let value = match date with "now" -> xmp_date (expand_date "now") | x -> x in
          set_metadata_from_bytes
            true (set_xmp_properties [((xmp, "MetadataDate"), true)] value xmldata) pdf

(* Set viewer preferences *)
let set_viewer_preference (key, value, version) pdf =
  match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
  | Some catalog ->
      let viewer_preferences =
        match Pdf.lookup_direct pdf "/ViewerPreferences" catalog with
        | Some d -> d
        | None -> Pdf.Dictionary []
      in
        let viewer_preferences' =
          Pdf.add_dict_entry viewer_preferences key value
        in
          let catalog' =
            Pdf.add_dict_entry catalog "/ViewerPreferences" viewer_preferences'
          in
            let catalognum = Pdf.addobj pdf catalog' in
              let trailerdict' =
                Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect catalognum)
              in
                {pdf with
                  Pdf.minor = max pdf.Pdf.minor version;
                  Pdf.root = catalognum;
                  Pdf.trailerdict = trailerdict'}
  | None -> error "bad root"

(* Set page layout *)
let set_page_layout pdf s =
  match s with
  | "SinglePage" | "OneColumn" | "TwoColumnLeft"
  | "TwoColumnRight" | "TwoPageLeft" | "TwoPageRight" ->
      begin match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
      | Some catalog ->
          let catalog' =
            Pdf.add_dict_entry catalog "/PageLayout" (Pdf.Name ("/" ^ s))
          in
            let catalognum = Pdf.addobj pdf catalog' in
              let trailerdict' =
                Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect catalognum)
              in
                {pdf with
                  Pdf.root = catalognum;
                  Pdf.trailerdict = trailerdict'}
      | None -> error "bad root"
      end
  | s -> error ("Unknown page layout " ^ s)

(* Set page mode *)
let set_page_mode pdf s =
  match s with
  | "UseNone" | "UseOutlines" | "UseThumbs"
  | "FullScreen" | "UseOC" | "UseAttachments" ->
      begin match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
      | Some catalog ->
          let catalog' =
            Pdf.add_dict_entry catalog "/PageMode" (Pdf.Name ("/" ^ s))
          in
            let catalognum = Pdf.addobj pdf catalog' in
              let trailerdict' =
                Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect catalognum)
              in
                {pdf with
                  Pdf.root = catalognum;
                  Pdf.trailerdict = trailerdict'}
      | None -> error "bad root"
      end
  | s -> error ("Unknown page mode " ^ s)

let set_non_full_screen_page_mode pdf s =
  match s with
  | "UseNone" | "UseOutlines" | "UseThumbs"
  | "UseOC" | "UseAttachments" ->
      begin match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
      | Some catalog ->
          let viewerprefs =
            match Pdf.lookup_direct pdf "/ViewerPreferences" catalog with
            | Some d -> d
            | None -> Pdf.Dictionary []
          in
            let viewerprefsnum =
              Pdf.addobj pdf (Pdf.add_dict_entry viewerprefs "/NonFullScreenPageMode" (Pdf.Name ("/" ^ s)))
            in
            let catalog' = Pdf.add_dict_entry catalog "/ViewerPreferences" (Pdf.Indirect viewerprefsnum)in
            let catalognum = Pdf.addobj pdf catalog' in
              let trailerdict' =
                Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect catalognum)
              in
                {pdf with
                  Pdf.root = catalognum;
                  Pdf.trailerdict = trailerdict'}
      | None -> error "bad root"
      end
  | s -> error ("Unknown non full screen page mode " ^ s)

(* Set open action *)
let set_open_action pdf ?dest fit pagenumber =
  if pagenumber > Pdfpage.endpage pdf || pagenumber < 0 then
    raise (error ("set_open_action: invalid page number " ^ string_of_int pagenumber))
  else
    let pageobjectnumber = select pagenumber (Pdf.page_reference_numbers pdf) in
      let destination =
        match dest with
        | Some s ->
            begin match Pdfread.parse_single_object s with
            | Pdf.Array (Pdf.Integer pagenum::more) ->
                begin try
                  let pageobjectnumber = select pagenum (Pdf.page_reference_numbers pdf) in
                    Pdf.Array (Pdf.Indirect pageobjectnumber::more)
                with
                  _ -> raise (Pdf.PDFError ("bad page number in custom destination " ^ string_of_int pagenumber))
                end
            | _ | exception _ ->
              raise (Pdf.PDFError "Bad destination syntax")
            end
        | None ->
            if fit then
              Pdf.Array [Pdf.Indirect pageobjectnumber; Pdf.Name "/Fit"]
            else
              Pdf.Array [Pdf.Indirect pageobjectnumber; Pdf.Name "/XYZ"; Pdf.Null; Pdf.Null; Pdf.Null]
      in
        let open_action =
          Pdf.Dictionary [("/D", destination); ("/S", Pdf.Name "/GoTo")]
        in
          match Pdf.lookup_direct pdf "/Root" pdf.Pdf.trailerdict with
          | Some catalog ->
              let catalog' =
                Pdf.add_dict_entry catalog "/OpenAction" open_action
              in
                let catalognum = Pdf.addobj pdf catalog' in
                  let trailerdict' =
                    Pdf.add_dict_entry pdf.Pdf.trailerdict "/Root" (Pdf.Indirect catalognum)
                  in
                    {pdf with Pdf.root = catalognum; Pdf.trailerdict = trailerdict'}
          | None -> error "bad root"

let set_version v pdf =
  pdf.Pdf.minor <- v
