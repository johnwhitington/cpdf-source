(* cpdf command line tools *)
let agpl = true
let major_version = 3
let minor_version = 0
let minor_minor_version = 0
let version_date = "(to come)"

open Pdfutil
open Pdfio

let _ = set Pdfe.suppress_adjacent_duplicates
let _ = Random.self_init ()

type attachment =
  {ofilename : string;
   mutable odescription : string option;
   mutable orelationship : string option}

let combine_with_spaces strs =
  String.trim
    (fold_left (fun x y -> x ^ (if x <> "" then " " else "") ^ y) "" strs)

let tempfiles = ref []

(* The names of all files read as input, so that we can detect output to the same file. *)
let input_filenames = ref []

let exit n =
  begin try iter Sys.remove !tempfiles with _ -> exit n end;
  exit n

let null () = ()

let initial_file_size = ref 0

let empty = Pdf.empty ()

(* Wrap up the file reading functions to exit with code 1 when an encryption
problem occurs. This happens when object streams are in an encrypted document
and so it can't be read without the right password... The existing error
handling only dealt with the case where the document couldn't be decrypted once
it had been loaded. *)
(* Likewise, if an earlier revision than the latest was asked for, but it is
malformed, camlpdf refuses to read it, since only the latest revision can be
reconstructed. Reconstructing with gs would not help either, for the same
reason, so this is a soft error too. *)
let soften_read_error = function
  | Pdf.PDFError s when String.starts_with ~prefix:"Encryption" s ->
      raise (Cpdferror.SoftError "Bad owner or user password when reading document")
  | Pdf.PDFError s when String.starts_with ~prefix:"Cannot read revision " s ->
      raise (Cpdferror.SoftError s)
  | e -> raise e

(* Passwords for an AES256-encrypted file must be processed with SASLprep
before CamlPDF is given them (see Cpdfsaslprep). The caller of
pdfread_pdf_of_input must do so, since the file must be looked at with an input
of its own. *)
let pdfread_pdf_of_input ?revision a b c =
  try Pdfread.pdf_of_input ?revision a b c with e -> soften_read_error e

let pdfread_pdf_of_channel_lazy ?revision ?source b c d =
  let b, c = Cpdfsaslprep.prepare_for_read (fun () -> Cpdfsaslprep.channel_is_aes256 ?revision d) b c in
    try Pdfread.pdf_of_channel_lazy ?revision ?source b c d with e -> soften_read_error e

let pdfread_pdf_of_file ?revision a b c =
  let a, b = Cpdfsaslprep.prepare_for_read (fun () -> Cpdfsaslprep.file_is_aes256 ?revision c) a b in
    try Pdfread.pdf_of_file ?revision a b c with e -> soften_read_error e

let optstring = function
  | "" -> None
  | x -> Some x

let _ =
  set_binary_mode_in stdin true;
  set_binary_mode_out stdout true

let stay_on_error = ref false

exception StayOnError

(* Fatal error reporting. *)
let error s =
  Pdfe.log (s ^ "\nUse -help for help.\n");
  if not !stay_on_error then exit 2 else raise StayOnError

let soft_error s =
  Pdfe.log (Printf.sprintf "%s\n" s);
  if not !stay_on_error then exit 1 else raise StayOnError

(* A lazy read parses each object only when it is first used. So a damaged file
   can fail after reading has finished, beyond the reach of the malformed-file
   repair which an eager read would have done. Commands which read lazily catch
   such a failure and read the file again eagerly. This decides which exceptions
   qualify: not our own errors, and not those a second read could not cure. *)
let lazy_read_failed = function
  | Cpdferror.SoftError _ | Cpdferror.HardError _ | StayOnError | Sys_error _ | Out_of_memory | Sys.Break -> false
  | _ -> true

let parse_pagespec pdf spec =
  try Cpdfpagespec.parse_pagespec pdf spec with
    Failure x -> error x

(* Parse a page specification which must describe a single page. *)
let parse_single_page name pdf spec =
  match if spec = "" then [] else parse_pagespec pdf spec with
  | [x] -> x
  | _ -> error (name ^ ": page specification does not describe a single page")

(* Split <page>,<font name> at the first comma which is not in a page label. *)
let split_page_and_font spec =
  let rec split a = function
    | '['::t ->
        let _, rest = Cpdfpagespec.read_label t in
          split (rev (take t (length t - length rest)) @ '['::a) rest
    | ','::t -> Some (implode (rev a), implode t)
    | h::t -> split (h::a) t
    | [] -> None
  in
    try split [] (explode spec) with Cpdfpagespec.PageSpecBadSyntax -> None

(* Operations. *)
type op =
  | CopyFont of string
  | CountPages
  | Version
  | Encrypt
  | Decrypt
  | StampOn of string
  | StampUnder of string
  | CombinePages of string
  | TwoUp
  | TwoUpStack
  | Impose of bool
  | RemoveBookmarks
  | AddBookmarks of string
  | AddText of string
  | AddRectangle
  | RemoveText
  | Draft
  | PadBefore
  | PadAfter
  | PadEvery of int
  | PadMultiple of int
  | PadMultipleBefore of int
  | Shift
  | ShiftBoxes
  | Scale
  | ScaleToFit
  | Stretch
  | CenterToFit
  | ScaleContents of float
  | AttachFile of attachment list
  | RemoveAttachedFiles
  | ListAttachedFiles
  | DumpAttachedFiles
  | RemoveAnnotations
  | ListAnnotations
  | CopyAnnotations of string
  | SetAnnotations of string
  | Merge
  | Split
  | SplitOnBookmarks of int
  | SplitMax of int
  | Spray
  | Clean
  | Info
  | PageInfo
  | Metadata
  | SetMetadata of string
  | RemoveMetadata of bool
  | ExtractMetadata
  | Fonts
  | RemoveFonts
  | Compress
  | Decompress
  | Crop
  | Trim
  | Bleed
  | Art
  | RemoveCrop
  | RemoveArt
  | RemoveTrim
  | RemoveBleed
  | CopyBox
  | MediaBox
  | HardBox of string
  | UserUnits of float
  | Rotate of int
  | Rotateby of int
  | RotateContents of float
  | Upright
  | VFlip
  | HFlip
  | ThinLines of float
  | SetAuthor of string
  | SetTitle of string
  | SetSubject of string
  | SetKeywords of string
  | SetCreate of string
  | SetModify of string
  | SetCreator of string
  | SetProducer of string
  | SetTrapped
  | SetUntrapped
  | SetVersion of int
  | ListBookmarks
  | SetPageLayout of string
  | SetPageMode of string
  | SetNonFullScreenPageMode of string
  | HideToolbar of bool
  | HideMenubar of bool
  | HideWindowUI of bool
  | FitWindow of bool
  | CenterWindow of bool
  | DisplayDocTitle of bool
  | Presentation
  | ChangeId
  | RemoveId
  | CopyId of string
  | BlackText
  | BlackLines
  | BlackFills
  | ExtractImages
  | ExtractSingleImage of int
  | ListImages
  | ImageResolution of float
  | MissingFonts
  | ExtractFontFile of string
  | OpenAtPage of string
  | OpenAtPageFit of string
  | OpenAtPageCustom of string
  | AddPageLabels
  | AddPageLabelsJSON of string
  | RemovePageLabels
  | PrintPageLabels
  | RemoveDictEntry of string
  | ReplaceDictEntry of string
  | PrintDictEntry of string
  | ListSpotColours
  | RemoveSpotColour of string
  | RemoveClipping
  | JoinContentStreams
  | SetMetadataDate of string
  | CreateMetadata
  | EmbedMissingFonts
  | BookmarksOpenToLevel of int
  | CreatePDF
  | RemoveAllText
  | ShowBoxes
  | TrimMarks
  | Prepend of string
  | Postpend of string
  | OutputJSON
  | OCGCoalesce
  | OCGList
  | OCGReplace of string
  | OCGRename
  | OCGOrderAll
  | OCGRemove
  | StampAsXObject of string
  | PrintFontEncoding of string
  | TableOfContents
  | Typeset of string
  | TextWidth of string
  | Draw
  | Composition of bool
  | Chop of int * int
  | ChopHV of bool * float
  | ProcessImages
  | ExtractStream of string
  | ReplaceStream of string
  | PrintObj of string
  | ReplaceObj of string * string
  | RemoveObj of string
  | Verify of string
  | MarkAs of Cpdfua.subformat
  | RemoveMark of Cpdfua.subformat
  | PrintStructTree
  | ExtractStructTree
  | ReplaceStructTree of string
  | RemoveStructTree
  | MarkAsArtifact
  | SetLanguage of string
  | Redact
  | RedactShape of string
  | RedactApply
  | RedactApplyType of string
  | Rasterize
  | OutputImage
  | ContainsJavaScript
  | CheckTransparency
  | RemoveJavaScript
  | Portfolio
  | RemoveArticleThreads
  | RemovePagePiece
  | RemoveSearchIndex
  | RemoveOutputIntents
  | RemoveWebCapture
  | RemoveProcsets
  | Summary
  | Revisions
  | SigInfo
  | AddAttachedFilesJSON of string
  | RemoveStreamContent
  | ShowBoundingBoxes of string
  | RevealText
  | PageContentJSON
  | TestExtractText
  | AddAnnotation
  | RemoveMarkedContent
  | RemoveAcroForm
  | FlattenAnnotations
  | Sanitize
  | RemovePageComments
  | RemoveThumbnails

let string_of_op = function
  | PrintFontEncoding _ -> "PrintFontEncoding"
  | PrintDictEntry _ -> "PrintDictEntry"
  | Impose _ -> "Impose"
  | CopyFont _ -> "CopyFont"
  | CountPages -> "CountPages"
  | Version -> "Version"
  | Encrypt -> "Encrypt"
  | Decrypt -> "Decrypt"
  | StampOn _ -> "StampOn"
  | StampUnder _ -> "StampUnder"
  | CombinePages _ -> "CombinePages"
  | TwoUp -> "TwoUp"
  | TwoUpStack -> "TwoUpStack"
  | RemoveBookmarks -> "RemoveBookmarks"
  | AddBookmarks _ -> "AddBookmarks"
  | AddText _ -> "AddText"
  | AddRectangle -> "AddRectangle"
  | RemoveText -> "RemoveText"
  | Draft -> "Draft"
  | PadBefore -> "PadBefore"
  | PadAfter -> "PadAfter"
  | PadEvery _ -> "PadEvery"
  | PadMultiple _ -> "PadMultiple"
  | PadMultipleBefore _ -> "PadMultipleBefore"
  | Shift -> "Shift"
  | ShiftBoxes -> "ShiftBoxes"
  | Scale -> "Scale"
  | ScaleToFit -> "ScaleToFit"
  | Stretch -> "Stretch"
  | CenterToFit -> "CenterToFit"
  | ScaleContents _ -> "ScaleContents"
  | AttachFile _ -> "AttachFile"
  | RemoveAttachedFiles -> "RemoveAttachedFiles"
  | ListAttachedFiles -> "ListAttachedFiles"
  | DumpAttachedFiles -> "DumpAttachedFiles"
  | RemoveAnnotations -> "RemoveAnnotations"
  | ListAnnotations -> "ListAnnotations"
  | CopyAnnotations _ -> "CopyAnnotations"
  | SetAnnotations _ -> "SetAnnotations"
  | Merge -> "Merge"
  | Split -> "Split"
  | SplitOnBookmarks _ -> "SplitOnBookmarks"
  | SplitMax _ -> "SplitMax"
  | Spray -> "Spray"
  | Clean -> "Clean"
  | Info -> "Info"
  | PageInfo -> "PageInfo"
  | Metadata -> "Metadata"
  | SetMetadata _ -> "SetMetadata"
  | RemoveMetadata _ -> "RemoveMetadata"
  | ExtractMetadata -> "ExtractMetadata"
  | Fonts -> "Fonts"
  | RemoveFonts -> "RemoveFonts"
  | Compress -> "Compress"
  | Decompress -> "Decompress"
  | Crop -> "Crop"
  | RemoveCrop -> "RemoveCrop"
  | CopyBox -> "CopyBox"
  | MediaBox -> "MediaBox"
  | HardBox _ -> "HardBox"
  | UserUnits _ -> "UserUnits"
  | Rotate _ -> "Rotate"
  | Rotateby _ -> "Rotateby"
  | RotateContents _ -> "RotateContents"
  | Upright -> "Upright"
  | VFlip -> "VFlip"
  | HFlip -> "HFlip"
  | ThinLines _ -> "ThinLines"
  | SetAuthor _ -> "SetAuthor"
  | SetTitle _ -> "SetTitle"
  | SetSubject _ -> "SetSubject"
  | SetKeywords _ -> "SetKeywords"
  | SetCreate _ -> "SetCreate"
  | SetModify _ -> "SetModify"
  | SetCreator _ -> "SetCreator"
  | SetProducer _ -> "SetProducer"
  | SetTrapped -> "SetTrapped"
  | SetUntrapped -> "SetUntrapped"
  | SetVersion _ -> "SetVersion"
  | ListBookmarks -> "ListBookmarks"
  | SetPageLayout _ -> "SetPageLayout"
  | SetPageMode _ -> "SetPageMode"
  | SetNonFullScreenPageMode _ -> "SetNonFullScreenPageMode" 
  | HideToolbar _ -> "HideToolbar"
  | HideMenubar _ -> "HideMenubar"
  | HideWindowUI _ -> "HideWindowUI"
  | FitWindow _ -> "FitWindow"
  | CenterWindow _ -> "CenterWindow"
  | DisplayDocTitle _ -> "DisplayDocTitle"
  | Presentation -> "Presentation"
  | ChangeId -> "ChangeId"
  | RemoveId -> "RemoveId"
  | CopyId _ -> "CopyId"
  | BlackText -> "BlackText"
  | BlackLines -> "BlackLines"
  | BlackFills -> "BlackFills"
  | ExtractImages -> "ExtractImages"
  | ExtractSingleImage _ -> "ExtractSingleImage"
  | ListImages -> "ListImages"
  | ImageResolution _ -> "ImageResolution"
  | MissingFonts -> "MissingFonts"
  | ExtractFontFile _ -> "ExtractFontFile"
  | OpenAtPage _ -> "OpenAtPage"
  | OpenAtPageFit _ -> "OpenAtPageFit"
  | OpenAtPageCustom _ -> "OpenAtPageCustom"
  | AddPageLabels -> "AddPageLabels"
  | AddPageLabelsJSON _ -> "AddPageLabelsJSON"
  | RemovePageLabels -> "RemovePageLabels"
  | PrintPageLabels -> "PrintPageLabels"
  | RemoveDictEntry _ -> "RemoveDictEntry"
  | ReplaceDictEntry _ -> "ReplaceDictEntry"
  | ListSpotColours -> "ListSpotColours"
  | RemoveSpotColour _ -> "RemoveSpotColour"
  | RemoveClipping -> "RemoveClipping"
  | JoinContentStreams -> "JoinContentStreams"
  | Trim -> "Trim"
  | Art -> "Art"
  | Bleed -> "Bleed"
  | RemoveArt -> "RemoveArt"
  | RemoveTrim -> "RemoveTrim"
  | RemoveBleed -> "RemoveBleed"
  | SetMetadataDate _ -> "SetMetadataDate"
  | CreateMetadata -> "CreateMetadata"
  | EmbedMissingFonts -> "EmbedMissingFonts"
  | BookmarksOpenToLevel _ -> "BookmarksOpenToLevel"
  | CreatePDF -> "CreatePDF"
  | RemoveAllText -> "RemoveAllText"
  | ShowBoxes -> "ShowBoxes"
  | TrimMarks -> "TrimMarks"
  | Prepend _ -> "Prepend"
  | Postpend _ -> "Postpend"
  | OutputJSON -> "OutputJSON"
  | OCGCoalesce -> "OCGCoalesce"
  | OCGList -> "OCGList"
  | OCGReplace _ -> "OCGReplace"
  | OCGRename -> "OCGRename"
  | OCGOrderAll -> "OCGOrderAll"
  | OCGRemove -> "OCGRemove"
  | StampAsXObject _ -> "StampAsXObject"
  | TableOfContents -> "TableOfContents"
  | Typeset _ -> "Typeset"
  | TextWidth _ -> "TextWidth"
  | Draw -> "Draw"
  | Composition _ -> "Composition"
  | Chop _ -> "Chop"
  | ChopHV _ -> "ChopHV"
  | ProcessImages -> "ProcessImages"
  | ExtractStream _ -> "ExtractStream"
  | ReplaceStream _ -> "ReplaceStream"
  | PrintObj _ -> "PrintObj"
  | ReplaceObj _ -> "ReplaceObj"
  | Verify _ -> "Verify"
  | MarkAs _ -> "MarkAs"
  | RemoveMark _ -> "RemoveMark"
  | PrintStructTree -> "PrintStructTree"
  | ExtractStructTree -> "ExtractStructTree"
  | ReplaceStructTree _ -> "ReplaceStructTree"
  | RemoveStructTree -> "RemoveStructTree"
  | MarkAsArtifact -> "MarkAsArtifact"
  | SetLanguage _ -> "SetLanguage"
  | Redact -> "Redact"
  | RedactShape _ -> "RedactShape"
  | RedactApply -> "RedactApply"
  | RedactApplyType _ -> "RedactApplyType"
  | Rasterize -> "Rasterize"
  | OutputImage -> "OutputImage"
  | RemoveObj _ -> "RemoveObj"
  | ContainsJavaScript -> "ContainsJavaScript"
  | CheckTransparency -> "CheckTransparency"
  | RemoveJavaScript -> "RemoveJavaScript"
  | Portfolio -> "Portfolio"
  | RemoveArticleThreads -> "RemoveArticleThreads"
  | RemovePagePiece -> "RemovePagePiece"
  | RemoveSearchIndex -> "RemoveSearchIndex"
  | RemoveOutputIntents -> "RemoveOutputIntents"
  | RemoveWebCapture -> "RemoveWebCapture"
  | RemoveProcsets -> "RemoveProcsets"
  | Summary -> "Summary"
  | Revisions -> "Revisions"
  | SigInfo -> "SigInfo"
  | AddAttachedFilesJSON _ -> "AddAttachedFilesJSON"
  | RemoveStreamContent -> "RemoveStreamContent"
  | ShowBoundingBoxes _ -> "ShowBoundingBoxes"
  | RevealText -> "RevealText"
  | PageContentJSON -> "PageContentJSON"
  | AddAnnotation -> "AddAnnotation"
  | RemoveMarkedContent -> "RemoveMarkedContent"
  | RemoveAcroForm -> "RemoveAcroForm"
  | TestExtractText -> "TestExtractText"
  | FlattenAnnotations -> "FlattenAnnotations"
  | Sanitize -> "Sanitize"
  | RemovePageComments -> "RemovePageComments"
  | RemoveThumbnails -> "RemoveThumbnails"

(* Inputs: filename, pagespec. *)
type input_kind = 
  | AlreadyInMemory of Pdf.t * string
  | InFile of string
  | StdIn

let string_of_input_kind = function
  | AlreadyInMemory (_, s) -> s
  | InFile s -> s
  | StdIn -> "Stdin"

type input =
  input_kind * string * string * string * bool ref * int option
  (* input kind, range, user_pw, owner_pw, was_decrypted_with_owner, revision *)

type output_method =
  | NoOutputSpecified
  | Stdout
  | File of string

(* Outputs are also added here, in case -spray is in use. *)
let spray_outputs = ref []

(* A list of PDFs to be output, if no output method was specified. *)
let output_pdfs : Pdf.t list ref = ref []

let standard_namespace = "http://iso.org/pdf/ssn"
let pdf2_namespace = "http://iso.org/pdf2/ssn"

let parse_link_redaction_spec = function
  | "remove,touches" -> Cpdfredact.LinkRemoveTouching
  | "remove,page" -> Cpdfredact.LinkRemovePage
  | "leave" -> Cpdfredact.LinkLeave
  | s -> error ("bad link redaction specification " ^ s)

let parse_structure_redaction_spec = function
  | "leave" -> Cpdfredact.StructLeave
  | "remove,innermost" -> Cpdfredact.StructRemoveInnermost
  | "remove,containing" -> Cpdfredact.StructRemoveContaining
  | "remove,all" -> Cpdfredact.StructRemoveAll
  | s -> error ("bad structure redaction specification " ^ s)

(* One item, or two separated by a comma. No whitespace. First is "remove" or
   "leave" or "chop", second is "encloses" or "touches" or "covers<n>" *)
let parse_redaction_spec s =
  let parse_redaction_operation l =
    match implode l with
    | "remove" -> Cpdfredact.Remove
    | "chop" -> Cpdfredact.Chop
    | "leave" -> Cpdfredact.Leave
    | _ -> error ("bad redaction specification " ^ s)
  in
  let parse_redaction_detection op l =
    match l with
    | 'c'::'o'::'v'::'e'::'r'::'s'::a::[] ->
        begin try Some (Cpdfredact.Covering (float_of_int (int_of_string (string_of_char a)))) with
        | _ -> error ("bad redaction percentage specification " ^ s)
        end
    | 'c'::'o'::'v'::'e'::'r'::'s'::a::b::[] ->
        begin try Some (Cpdfredact.Covering (float_of_int (int_of_string (string_of_char a ^ string_of_char b)))) with
        | _ -> error ("bad redaction percentage specification " ^ s)
        end
    | _ ->
      match implode l with
      | "touches" -> if op = Cpdfredact.Leave then error ("bad redaction specifiction " ^ s) else Some Cpdfredact.Touching
      | "encloses" -> if op = Cpdfredact.Leave then error ("bad redaction specifiction " ^ s) else Some Cpdfredact.Enclosing
      | "" -> if op = Cpdfredact.Leave then None else Some Cpdfredact.Touching
      | _ -> error ("bad redaction specification " ^ s)
  in
  let before, after = cleavewhile (neq ',') (explode s) in
  let op = parse_redaction_operation before in
    (op, parse_redaction_detection op (if after = [] then [] else tl after))

type args =
  {mutable op : op option;
   mutable preserve_objstm : bool;
   mutable create_objstm : bool;
   mutable out : output_method;
   mutable inputs : input list;
   mutable chunksize : int;
   mutable linearize : bool;
   mutable keeplinearize : bool;
   mutable rectangle : string;
   mutable coord : string;
   mutable duration : float option;
   mutable transition : string option;
   mutable horizontal : bool;
   mutable inward : bool;
   mutable direction : int;
   mutable effect_duration : float;
   mutable color : Cpdfutil.colour;
   mutable redaction_annotation_outline_color : Cpdfutil.colour;
   mutable redaction_annotation_fill_color : Cpdfutil.colour;
   mutable redaction_annotation_text_color : Cpdfutil.colour;
   mutable opacity : float;
   mutable position : Cpdfposition.position;
   mutable underneath : bool;
   mutable linespacing : float;
   mutable midline : bool;
   mutable topline : bool;
   mutable justification : Cpdfutil.justification;
   mutable bates : int;
   mutable batespad : int option;
   mutable prerotate : bool;
   mutable relative_to_box : string;
   mutable keepversion : bool;
   mutable bycolumns : bool;
   mutable pagerotation : int;
   mutable crypt_method : string;
   mutable owner : string;
   mutable user : string;
   mutable no_edit : bool;
   mutable no_print : bool;
   mutable no_copy : bool;
   mutable no_annot : bool;
   mutable no_forms : bool;
   mutable no_extract : bool;
   mutable no_assemble : bool;
   mutable no_hq_print : bool;
   mutable debug : bool;
   mutable debugcrypt : bool;
   mutable debugforce : bool;
   mutable boxes : bool;
   mutable encrypt_metadata : bool;
   mutable retain_numbering : bool;
   mutable process_struct_trees : bool;
   mutable orient : bool;
   mutable dpi : Cpdfimage.dpi option;
   mutable remove_duplicate_fonts : bool;
   mutable remove_duplicate_streams : bool;
   mutable raw : bool;
   mutable scale : float;
   mutable copyfontpage : int;
   mutable copyfontname : string option;
   mutable fast : bool;
   mutable dashrange : string;
   mutable outline : bool;
   mutable linewidth : float;
   mutable path_to_ghostscript : string;
   mutable path_to_im : string;
   mutable path_to_p2p : string;
   mutable path_to_jbig2enc : string;
   mutable path_to_jbig2dec : string;
   mutable frombox : string option;
   mutable tobox : string option;
   mutable mediabox_if_missing : bool;
   mutable topage : string option;
   mutable scale_stamp_to_fit : bool;
   mutable labelstyle : Pdfpagelabels.labelstyle;
   mutable labelprefix : string option;
   mutable labelstartval : int;
   mutable labelsprogress : bool;
   mutable squeeze : bool;
   mutable squeeze_recompress : bool;
   mutable squeeze_pagedata: bool;
   mutable squeeze_reprocess: bool;
   mutable original_filename : string;
   mutable was_encrypted : bool;
   mutable recrypt : bool;
   mutable was_decrypted_with_owner : bool;
   mutable creator : string option;
   mutable producer : string option;
   mutable padwith : string option;
   mutable alsosetxml : bool;
   mutable justsetxml : bool;
   mutable createxml : bool;
   mutable gs_malformed : bool;
   mutable gs_quiet : bool;
   mutable merge_add_bookmarks : bool;
   mutable merge_add_bookmarks_use_titles : bool;
   mutable createpdf_pages : int;
   mutable createpdf_pagesize : Pdfpaper.t;
   mutable removeonly : string option;
   mutable jsonparsecontentstreams : bool;
   mutable jsonnostreamdata : bool;
   mutable jsondecompressstreams : bool;
   mutable jsoncleanstrings : bool;
   mutable ocgrenamefrom : string;
   mutable ocgrenameto : string;
   mutable dedup : bool;
   mutable dedup_per_page : bool;
   mutable collate : int;
   mutable impose_columns : bool;
   mutable impose_rtl : bool;
   mutable impose_btt : bool;
   mutable impose_center : bool;
   mutable impose_margin : float;
   mutable impose_spacing : float;
   mutable impose_linewidth : float;
   mutable format_json : bool;
   mutable replace_dict_entry_value : Pdf.pdfobject;
   mutable dict_entry_search : Pdf.pdfobject option;
   mutable toc_title : string;
   mutable toc_bookmark : bool;
   mutable idir_only_pdfs : bool;
   mutable no_warn_rotate : bool;
   mutable jpegquality : float;
   mutable jpegqualitylossless : float;
   mutable jpeg2000qualitylossless : float;
   mutable jpegtojpegscale : float;
   mutable jpegtojpegdpi : float;
   mutable onebppmethod : string;
   mutable pixel_threshold : int;
   mutable length_threshold : int;
   mutable percentage_threshold : float;
   mutable dpi_threshold : float;
   mutable resample_factor : float;
   mutable resample_interpolate : bool;
   mutable jbig2_lossy_threshold : float;
   mutable extract_stream_decompress : bool;
   mutable verify_single : string option;
   mutable draw_struct_tree : bool;
   mutable subformat : Cpdfua.subformat option;
   mutable title : string option;
   mutable rast_device : string;
   mutable rast_res : float;
   mutable rast_annots : bool;
   mutable rast_antialias : bool;
   mutable rast_jpeg_quality : int;
   mutable rast_downsample : bool;
   mutable replace_stream_with : string;
   mutable output_unit : Pdfunits.t;
   mutable dot_leader : bool;
   mutable preserve_actions : bool;
   mutable decompress_just_content : bool;
   mutable portfolio_files : Cpdfportfolio.t list;
   mutable scale_to_fit_rotate : int;
   mutable include_data : bool;
   mutable inline : bool;
   mutable merge_masks : bool;
   mutable process_images_force : bool;
   mutable update : bool;
   mutable text_rotation : Cpdfaddtext.rotation;
   mutable url_border : bool;
   mutable show_bboxes_light : bool;
   mutable page_content_images : bool;
   mutable page_content_text : bool;
   mutable page_content_graphics : bool;
   mutable annotation_subtypes : Pdfannot.subtype list;
   mutable annotation_no_subtypes : Pdfannot.subtype list;
   mutable redact_annotations : Cpdfredact.spec;
   mutable redact_text : Cpdfredact.spec;
   mutable redact_images : Cpdfredact.spec;
   mutable redact_inline_images : Cpdfredact.spec;
   mutable redact_vectors : Cpdfredact.spec;
   mutable redact_bookmarks : Cpdfredact.link_spec;
   mutable redact_links : Cpdfredact.link_spec;
   mutable redact_invert : bool;
   mutable redact_show : bool;
   mutable redact_apply_appearance : bool;
   mutable redact_overlay_text : string option;
   mutable redact_overlay_repeat : bool;
   mutable redact_overlay_auto_size : bool;
   mutable redact_structure : Cpdfredact.struct_spec;
   mutable redaction_annotation_applied_opacity : float;
   mutable margin : float option;
   mutable rast_remake : bool;
   mutable only_invisible : bool;
   mutable redact_sanitize : bool}

let args =
  {op = None;
   preserve_objstm = true;
   create_objstm = false;
   out = NoOutputSpecified;
   inputs = [];
   chunksize = 1;
   linearize = false;
   keeplinearize = false;
   rectangle = "0 0 0 0";
   coord = "0 0";
   duration = None;
   transition = None;
   horizontal = true;
   inward = true;
   direction = 0;
   effect_duration = 1.;
   color = Cpdfutil.RGB (0., 0., 0.);
   redaction_annotation_outline_color = Cpdfutil.RGB (0.858826, 0.203918, 0.145096);
   redaction_annotation_fill_color = Cpdfutil.RGB (0., 0., 0.);
   redaction_annotation_text_color = Cpdfutil.RGB (0.858826, 0.203918, 0.145096);
   opacity = 1.;
   position = Cpdfposition.TopLeft (100., 100.);
   underneath = false;
   linespacing = 1.;
   midline = false;
   topline = false;
   justification = Cpdfutil.LeftJustify;
   bates = 0;
   batespad = None;
   prerotate = false;
   relative_to_box = "/MediaBox";
   keepversion = false;
   bycolumns = false;
   pagerotation = 0;
   crypt_method = "";
   owner = "";
   user = "";
   no_edit = false;
   no_print = false;
   no_copy = false;
   no_annot = false;
   no_forms = false;
   no_extract = false;
   no_assemble = false;
   no_hq_print = false;
   debug = false;
   debugcrypt = false;
   debugforce = false;
   boxes = false;
   encrypt_metadata = true;
   retain_numbering = false;
   process_struct_trees = false;
   orient = false;
   dpi = None;
   remove_duplicate_fonts = false;
   remove_duplicate_streams = false;
   raw = false;
   scale = 1.;
   copyfontpage = 1;
   copyfontname = None;
   fast = false;
   dashrange = "all";
   outline = false;
   linewidth = 1.0;
   path_to_ghostscript = begin match Sys.os_type with "Unix" -> "gs" | _ -> match Sys.word_size with 64 -> "gswin64c.exe" | _ -> "gswin32c.exe" end;
   path_to_im = begin match Sys.os_type with "Unix" -> "magick" | _ -> "magick.exe" end;
   path_to_p2p = "";
   path_to_jbig2enc = "";
   path_to_jbig2dec = "";
   frombox = None;
   tobox = None;
   mediabox_if_missing = false;
   topage = None;
   scale_stamp_to_fit = false;
   labelstyle = Pdfpagelabels.DecimalArabic;
   labelprefix = None;
   labelstartval = 1;
   labelsprogress = false;
   squeeze = false;
   squeeze_recompress = true;
   squeeze_pagedata = true;
   squeeze_reprocess = false;
   original_filename = "";
   was_encrypted = false;
   recrypt = false;
   was_decrypted_with_owner = false;
   producer = None;
   creator = None;
   padwith = None;
   alsosetxml = false;
   justsetxml = false;
   createxml = false;
   gs_malformed = false;
   gs_quiet = false;
   merge_add_bookmarks = false;
   merge_add_bookmarks_use_titles = false;
   createpdf_pages = 1;
   createpdf_pagesize = Pdfpaper.a4;
   removeonly = None;
   jsonparsecontentstreams = false;
   jsonnostreamdata = false;
   jsondecompressstreams = false;
   jsoncleanstrings = false;
   ocgrenamefrom = "";
   ocgrenameto = "";
   dedup = false;
   dedup_per_page = false;
   collate = 0;
   impose_columns = false;
   impose_rtl = false;
   impose_btt = false;
   impose_center = false;
   impose_margin = 0.;
   impose_spacing = 0.;
   impose_linewidth = 0.;
   format_json = false;
   replace_dict_entry_value = Pdf.Null;
   dict_entry_search = None;
   toc_title = "Table of Contents";
   toc_bookmark = true;
   idir_only_pdfs = false;
   no_warn_rotate = false;
   jpegquality = 100.;
   jpegqualitylossless = 101.;
   jpeg2000qualitylossless = 101.;
   jpegtojpegscale = 100.;
   jpegtojpegdpi = 0.;
   onebppmethod = "None";
   pixel_threshold = 25;
   length_threshold = 100;
   percentage_threshold = 99.;
   dpi_threshold = 0.;
   resample_factor = 101.;
   resample_interpolate = false;
   jbig2_lossy_threshold = 0.85;
   extract_stream_decompress = false;
   verify_single = None;
   draw_struct_tree = false;
   subformat = None;
   title = None;
   rast_device = "png16m";
   rast_res = 144.;
   rast_annots = false;
   rast_antialias = true;
   rast_jpeg_quality = 75;
   rast_downsample = false;
   replace_stream_with = "";
   output_unit = Pdfunits.PdfPoint;
   dot_leader = false;
   preserve_actions = false;
   decompress_just_content = false;
   portfolio_files = [];
   scale_to_fit_rotate = 0;
   include_data = false;
   inline = false;
   merge_masks = false;
   process_images_force = false;
   update = false;
   text_rotation = Cpdfaddtext.Rot0;
   url_border = false;
   show_bboxes_light = false;
   page_content_images = true;
   page_content_text = true;
   page_content_graphics = true;
   annotation_subtypes = [];
   annotation_no_subtypes = [];
   redact_text = (Remove, Some (Covering 25.));
   redact_images = (Leave, None);
   redact_inline_images = (Leave, None);
   redact_vectors = (Leave, None);
   redact_annotations = (Leave, None);
   redact_bookmarks = LinkLeave;
   redact_links = LinkLeave;
   redact_invert = false;
   redact_show = true;
   redact_apply_appearance = false;
   redact_overlay_text = None;
   redact_overlay_repeat = false;
   redact_overlay_auto_size = false;
   redact_structure = Cpdfredact.StructLeave;
   redaction_annotation_applied_opacity = 1.;
   margin = None;
   rast_remake = false;
   only_invisible = false;
   redact_sanitize = false}

(* Do not reset original_filename or was_encrypted or
was_decrypted_with_owner or recrypt or producer or creator or path_to_* or
gs_malformed or gs_quiet or no-warn-rotate, since we want these to work
across ANDs. Or squeeze options: a little odd, but we want it to happen on
eventual output. Or -debug-force (from v2.6). *)
let reset_arguments () =
  args.op <- None;
  args.preserve_objstm <- true;
  args.create_objstm <- false;
  args.out <- NoOutputSpecified;
  args.inputs <- [];
  args.chunksize <- 1;
  args.linearize <- false;
  args.keeplinearize <- false;
  args.rectangle <- "0 0 0 0";
  args.coord <- "0 0";
  args.duration <- None;
  args.transition <- None;
  args.horizontal <- true;
  args.inward <- true;
  args.direction <- 0;
  args.effect_duration <- 1.;
  Cpdfdrawcontrol.reset_font_state ();
  args.color <- Cpdfutil.RGB (0., 0., 0.);
  args.redaction_annotation_outline_color <- Cpdfutil.RGB (0.858826, 0.203918, 0.145096);
  args.redaction_annotation_fill_color <- Cpdfutil.RGB (0., 0., 0.);
  args.redaction_annotation_text_color <- Cpdfutil.RGB (0.858826, 0.203918, 0.145096);
  args.opacity <- 1.;
  args.position <- Cpdfposition.TopLeft (100., 100.);
  args.underneath <- false;
  args.linespacing <- 1.;
  args.midline <- false;
  args.topline <- false;
  args.justification <- Cpdfutil.LeftJustify;
  args.bates <- 0;
  args.batespad <- None;
  args.prerotate <- false;
  args.relative_to_box <- "/MediaBox";
  args.keepversion <- false;
  args.bycolumns <- false;
  args.pagerotation <- 0;
  args.crypt_method <- "";
  args.owner <- "";
  args.user <- "";
  args.no_edit <- false;
  args.no_print <- false;
  args.no_copy <- false;
  args.no_annot <- false;
  args.no_forms <- false;
  args.no_extract <- false;
  args.no_assemble <- false;
  args.no_hq_print <- false;
  args.debug <- false;
  args.debugcrypt <- false;
  args.boxes <- false;
  args.encrypt_metadata <- true;
  args.retain_numbering <- false;
  args.process_struct_trees <- false;
  args.orient <- false;
  args.dpi <- None;
  args.remove_duplicate_fonts <- false;
  args.remove_duplicate_streams <- false;
  args.raw <- false;
  args.scale <- 1.;
  args.copyfontpage <- 1;
  args.copyfontname <- None;
  args.fast <- false;
  args.dashrange <- "all";
  args.outline <- false;
  args.linewidth <- 1.0;
  args.frombox <- None;
  args.tobox <- None;
  args.mediabox_if_missing <- false;
  args.topage <- None;
  args.scale_stamp_to_fit <- false;
  args.labelstyle <- Pdfpagelabels.DecimalArabic;
  args.labelprefix <- None;
  args.labelstartval <- 1;
  args.labelsprogress <- false;
  args.padwith <- None;
  args.alsosetxml <- false;
  args.justsetxml <- false;
  args.createxml <- false;
  args.merge_add_bookmarks <- false;
  args.merge_add_bookmarks_use_titles <- false;
  args.createpdf_pages <- 1;
  args.createpdf_pagesize <- Pdfpaper.a4;
  args.removeonly <- None;
  args.jsonparsecontentstreams <- false;
  args.jsonnostreamdata <- false;
  args.jsondecompressstreams <- false;
  args.jsoncleanstrings <- false;
  args.ocgrenamefrom <- "";
  args.ocgrenameto <- "";
  args.dedup <- false;
  args.dedup_per_page <- false;
  args.collate <- 0;
  args.impose_columns <- false;
  args.impose_rtl <- false;
  args.impose_btt <- false;
  args.impose_center <- false;
  args.impose_margin <- 0.;
  args.impose_spacing <- 0.;
  args.impose_linewidth <- 0.;
  args.format_json <- false;
  args.replace_dict_entry_value <- Pdf.Null;
  args.dict_entry_search <- None;
  args.toc_title <- "Table of Contents";
  args.toc_bookmark <- true;
  args.idir_only_pdfs <- false;
  args.jpegquality <- 100.;
  args.jpegqualitylossless <- 101.;
  args.jpeg2000qualitylossless <- 101.;
  args.onebppmethod <- "None";
  args.pixel_threshold <- 25;
  args.length_threshold <- 100;
  args.percentage_threshold <- 99.;
  args.dpi_threshold <- 0.;
  args.resample_factor <- 101.;
  args.resample_interpolate <- false;
  args.jbig2_lossy_threshold <- 0.85;
  args.extract_stream_decompress <- false;
  clear Cpdfdrawcontrol.fontpack_initialised;
  args.verify_single <- None;
  args.draw_struct_tree <- false;
  args.subformat <- None;
  args.title <- None;
  args.rast_device <- "png16m";
  args.rast_res <- 144.;
  args.rast_annots <- false;
  args.rast_antialias <- true;
  args.rast_jpeg_quality <- 75;
  args.rast_downsample <- false;
  args.replace_stream_with <- "";
  args.output_unit <- Pdfunits.PdfPoint;
  args.dot_leader <- false;
  args.preserve_actions <- false;
  args.decompress_just_content <- false;
  args.portfolio_files <- [];
  args.scale_to_fit_rotate <- 0;
  args.include_data <- false;
  args.inline <- false;
  args.merge_masks <- false;
  args.process_images_force <- false;
  args.update <- false;
  args.text_rotation <- Cpdfaddtext.Rot0;
  args.url_border <- false;
  args.show_bboxes_light <- false;
  args.page_content_images <- true;
  args.page_content_text <- true;
  args.page_content_graphics <- true;
  args.annotation_no_subtypes <- [];
  args.redact_text <- (Remove, Some (Covering 25.));
  args.redact_images <- (Leave, None);
  args.redact_inline_images <- (Leave, None);
  args.redact_vectors <- (Leave, None);
  args.redact_annotations <- (Leave, None);
  args.redact_bookmarks <- LinkLeave;
  args.redact_links <- LinkLeave;
  args.redact_invert <- false;
  args.redact_show <- true;
  args.redact_apply_appearance <- false;
  args.redact_overlay_text <- None;
  args.redact_overlay_repeat <- false;
  args.redact_overlay_auto_size <- false;
  args.redact_structure <- Cpdfredact.StructLeave;
  args.redaction_annotation_applied_opacity <- 1.;
  args.margin <- None;
  args.rast_remake <- false;
  args.only_invisible <- false;
  args.redact_sanitize <- false

let get_pagespec () =
  match args.inputs with
  | (_, ps, _, _, _, _)::_ -> ps
  | _ -> error "No range specified for input, or specified too late."

let string_of_permission = function
  | Pdfcrypt.NoEdit -> "No edit"
  | Pdfcrypt.NoPrint -> "No print" 
  | Pdfcrypt.NoCopy -> "No copy"
  | Pdfcrypt.NoAnnot -> "No annotate"
  | Pdfcrypt.NoForms -> "No edit forms"
  | Pdfcrypt.NoExtract -> "No extract"
  | Pdfcrypt.NoAssemble -> "No assemble"
  | Pdfcrypt.NoHqPrint -> "No high-quality print"

let getpermissions pdf =
  fold_left
    (fun x y -> if x = "" then x ^ y else x ^ ", " ^ y)
    ""
    (map string_of_permission (Pdfread.permissions pdf))

let banlist_of_args () =
  let l = ref [] in
    if args.no_edit then l =| Pdfcrypt.NoEdit;
    if args.no_print then l =| Pdfcrypt.NoPrint;
    if args.no_copy then l =| Pdfcrypt.NoCopy;
    if args.no_annot then l =| Pdfcrypt.NoAnnot;
    if args.no_forms then l =| Pdfcrypt.NoForms;
    if args.no_extract then l =| Pdfcrypt.NoExtract;
    if args.no_assemble then l =| Pdfcrypt.NoAssemble;
    if args.no_hq_print then l =| Pdfcrypt.NoHqPrint;
    !l

(* If a file is encrypted, decrypt it using the owner password or, if not
present, the user password. If the user password is used, the operation to be
performed is checked to see if it's allowable under the permissions regime. *)
let banned banlist = function
  | Decrypt | Encrypt -> true
  | AddBookmarks _ | PadBefore | PadAfter | PadEvery _ | PadMultiple _ | PadMultipleBefore _
  | Merge | Split | SplitOnBookmarks _ | SplitMax _ | Spray | RotateContents _ | Rotate _
  | Rotateby _ | Upright | VFlip | HFlip | Impose _ | Chop _ | ChopHV _ | Redact | RedactShape _
  | RedactApply | RedactApplyType _ | Portfolio ->
      mem Pdfcrypt.NoAssemble banlist
  | TwoUp | TwoUpStack | RemoveBookmarks | AddRectangle | RemoveText|
    Draft | Shift | ShiftBoxes | Scale | ScaleToFit|Stretch|CenterToFit|RemoveAttachedFiles|
    RemoveAnnotations|RemoveFonts|Crop|RemoveCrop|Trim|RemoveTrim|Bleed|RemoveBleed|Art|RemoveArt|
    CopyBox|MediaBox|HardBox _|UserUnits _|SetTrapped|SetUntrapped|Presentation|
    BlackText|BlackLines|BlackFills|CopyFont _|StampOn _|StampUnder _|StampAsXObject _|CombinePages _|
    AddText _|ScaleContents _|AttachFile _| ThinLines _ | RemoveClipping | JoinContentStreams | RemoveAllText | RemoveSpotColour _
  | Prepend _ | Postpend _ | Draw | ProcessImages ->
      mem Pdfcrypt.NoEdit banlist
  | _ -> false

let operation_allowed pdf banlist op =
  args.debugforce || 
  match op with
  | None ->
      if args.debugcrypt then Printf.printf "operation is None, so allowed!\n";
      true (* Merge *) (* changed to allow it *)
  | Some op ->
      if args.debugcrypt then Printf.printf "operation_allowed: op = %s\n" (string_of_op op);
      if args.debugcrypt then Printf.printf "Permissions: %s\n" (getpermissions pdf);
      not (banned banlist op)

let decrypt_if_necessary (_, _, user_pw, owner_pw, was_dec_with_owner, _) op pdf =
  if args.debugcrypt then
    begin match op with
      None -> flprint "decrypt_if_necessary: op = None\n"
    | Some x -> Printf.printf "decrypt_if_necessary: op = %s\n" (string_of_op x)
    end;
  if not (Pdfcrypt.is_encrypted pdf) then pdf else
    let user_pw = Cpdfsaslprep.prepare_for_pdf pdf user_pw
    and owner_pw = Cpdfsaslprep.prepare_for_pdf pdf owner_pw in
      match Pdfcrypt.decrypt_pdf_owner owner_pw pdf with
      | Some pdf ->
          args.was_decrypted_with_owner <- true;
          was_dec_with_owner := true;
          if args.debugcrypt then Printf.printf "Managed to decrypt with owner password\n";
          pdf
      | _ ->
        if args.debugcrypt then Printf.printf "Couldn't decrypt with owner password %s\n" owner_pw;
        match
          if args.debugcrypt then Printf.printf "call decrypt_pdf user\n";
          let r = Pdfcrypt.decrypt_pdf user_pw pdf in
          if args.debugcrypt then Printf.printf "returned from decrypt_pdf\n";
          r
        with
        | Some pdf, permissions ->
            if args.debugcrypt then Printf.printf "Managed to decrypt with user password\n";
            if operation_allowed pdf permissions op
              then pdf
              else soft_error "User password cannot give permission for this operation. Supply owner password or add -decrypt-force to decrypt automatically."
        | _ ->
           if args.debugcrypt then Printf.printf "Failed to decrypt with user password: raising soft_error";
           soft_error "Failed to decrypt file: wrong password?"

(* Read a secondary file, such as a stamp, a padding file or the "over" file of
-combine-pages, decrypting it if encrypted. There is nowhere to give a password
for such a file (except, for some operations, the main input's passwords, which
are tried), so the blank user password is tried too. Otherwise, its encrypted
streams would be used as if they were not. *)
let read_secondary_pdf ?(user_pw = "") ?(owner_pw = "") filename =
  let pdf = pdfread_pdf_of_file (optstring user_pw) (optstring owner_pw) filename in
    if not (Pdfcrypt.is_encrypted pdf) then pdf else
      let decrypted =
        List.find_map
          (fun f -> try f () with _ -> None)
          [(fun () -> Pdfcrypt.decrypt_pdf_owner (Cpdfsaslprep.prepare_for_pdf pdf owner_pw) pdf);
           (fun () -> fst (Pdfcrypt.decrypt_pdf (Cpdfsaslprep.prepare_for_pdf pdf user_pw) pdf));
           (fun () -> fst (Pdfcrypt.decrypt_pdf "" pdf))]
      in
        match decrypted with
        | Some pdf -> pdf
        | None -> soft_error (Printf.sprintf "%s is encrypted with a user password. Decrypt it first." filename)

(* Output Page Count *)
let output_page_count pdf =
  Printf.printf "%i\n" ((if args.fast then Pdfpage.endpage_fast else Pdfpage.endpage) pdf)

let detect_duplicate_op op =
  match args.op with
    None | Some Shift -> ()
  | _ ->
      Pdfe.log (Printf.sprintf "Operation %s already specified, so cannot specify operation %s.\nUse AND from Chapter 1 of the manual to chain commands together.\n"
      (string_of_op (unopt args.op)) (string_of_op op));
      exit 1

let setop op () =
  detect_duplicate_op op;
  args.op <- Some op

let set_input_image ?orientation ~file_resolution f s =
  try
    let fh = open_in_bin s in
    let pdf = Cpdfimage.image_of_input ?subformat:args.subformat ?title:args.title ?orientation ?dpi:args.dpi ~file_resolution ~process_struct_tree:args.process_struct_trees f (Pdfio.input_of_channel fh) in
      begin try close_in fh with _ -> () end;
      args.original_filename <- s;
      args.create_objstm <- true;
      args.inputs <- (AlreadyInMemory (pdf, s), "all", "", "", ref false, None)::args.inputs
  with
    Sys_error _ -> error ("Image file not found " ^ s)

let jbig2_global = ref None

let set_dpi s =
  args.dpi <-
    match s, float_of_string_opt s with
    | "auto", _ -> Some Cpdfimage.AutoDPI
    | _, Some x when x > 0. && x < infinity -> Some (Cpdfimage.DPI x)
    | _ -> error "-dpi: must be auto or a positive number"

let set_input_png s = set_input_image ~file_resolution:Cpdfpng.png_resolution (fun pdf -> Cpdfimage.obj_of_png_data ~importing:true pdf) s

let set_input_jpeg s =
  let orientation = if args.orient then Some Cpdfjpeg.jpeg_orientation else None in
    set_input_image ?orientation ~file_resolution:Cpdfjpeg.jpeg_resolution (fun _ -> Cpdfimage.obj_of_jpeg_data) s

let set_input_jpeg2000 s = set_input_image ~file_resolution:Cpdfjpeg2000.jpeg2000_resolution (fun _ -> Cpdfimage.obj_of_jpeg2000_data) s

let set_input_jbig2 s =
  set_input_image
    ~file_resolution:Cpdfimage.jbig2_resolution
    (fun _ -> Cpdfimage.obj_of_jbig2_data ?global:!jbig2_global) s;
  args.remove_duplicate_streams <- true
let encrypt_to_collect = ref 0

let anon_fun s =
  try
    match !encrypt_to_collect with
    | 3 ->
        detect_duplicate_op Encrypt;
        if args.op = None then args.op <- Some Encrypt; (* Could be additional to -split *)
        begin match s with
        | "40bit" | "128bit" | "AES" | "AES256" | "AES256ISO" -> args.crypt_method <- s
        | _ -> error ("Unsupported encryption method " ^ s)
        end;
        decr encrypt_to_collect
    | 2 -> args.owner <- s; decr encrypt_to_collect
    | 1 -> args.user <- s; decr encrypt_to_collect
    | 0 ->
      let before, after = cleavewhile (neq '=') (explode s) in
        begin match implode before with
        | "user" ->
            begin match args.inputs with
            | [] -> ()
            | (a, b, _, e, f, g)::more ->
                args.inputs <- (a, b, implode (tl after), e, f, g)::more
            end
        | "owner" ->
            begin match args.inputs with
            | [] -> ()
            | (a, b, d, _, f, g)::more ->
                args.inputs <- (a, b, d, implode (tl after), f, g)::more
            end
        | _ -> raise Not_found
        end
    | _ -> assert false
  with
    Not_found ->
      try
        ignore (String.index s '.');
        begin match rev (explode s) with
        | a::b::c::d::e::'.'::r when implode (map Char.uppercase_ascii [e; d; c; b; a]) = "JBIG2" -> set_input_jbig2 s
        | a::b::c::d::'.'::r when implode (map Char.uppercase_ascii [d; c; b; a]) = "JPEG" -> set_input_jpeg s
        | a::b::c::'.'::r when implode (map Char.uppercase_ascii [c; b; a]) = "JPG" -> set_input_jpeg s
        | a::b::c::'.'::r when implode (map Char.uppercase_ascii [c; b; a]) = "JP2" -> set_input_jpeg2000 s
        | a::b::c::'.'::r when implode (map Char.uppercase_ascii [c; b; a]) = "JPX" -> set_input_jpeg2000 s
        | a::b::c::'.'::r when implode (map Char.uppercase_ascii [c; b; a]) = "JPF" -> set_input_jpeg2000 s
        | a::b::c::'.'::r when implode (map Char.uppercase_ascii [c; b; a]) = "PNG" -> set_input_png s
        | _ -> args.inputs <- (InFile s, "all", "", "", ref false, None)::args.inputs
        end;
        args.original_filename <- s
      with
        Not_found ->
          match args.inputs with
          | [] ->
              Pdfe.log (Printf.sprintf "Warning: '%s' ignored\n" s)
          | (a, _, d, e, f, g)::t ->
               args.inputs <- (a, s, d, e, f, g)::t

(* Parsing the control file *)
let rec getuntilendquote prev = function
  | [] -> implode (rev prev), []
  | '"'::t -> implode (rev prev), t
  | '\\'::'"'::t -> getuntilendquote ('"'::prev) t
  | h::t -> getuntilendquote (h::prev) t

let rec getarg prev = function
  | [] -> implode (rev prev), []
  | h::t ->
      if Pdf.is_whitespace h
        then implode (rev prev), t
        else getarg (h::prev) t

let rec parse_chars args = function
  | [] -> rev args
  | h::more when Pdf.is_whitespace h ->
      parse_chars args more
  | '"'::more ->
      let this, rest = getuntilendquote [] more in
        parse_chars (this::args) rest
  | h::t ->
      let this, rest = getarg [] (h::t) in
        parse_chars (this::args) rest

let setimageresolution f =
  detect_duplicate_op (ImageResolution f);
  args.op <- Some (ImageResolution f)

let logto = ref None

let pdf_or_json s =
  match explode s with
  | 'P'::'D'::'F'::r -> Pdfread.parse_single_object (implode r)
  | _ -> Cpdfjson.object_of_json (Cpdfyojson.Safe.from_string s)

let setjpeg2000qualitylossless q =
  args.jpeg2000qualitylossless <- q

let annotation_subtypes_of_string s =
  match Pdfread.parse_single_object ("[" ^ s ^ "]") with
  | Pdf.Array l -> option_map (function Pdf.Name n -> Some (Cpdfannot.subtype_of_string n) | _ -> None) l
  | _ -> []
  | exception _ -> []

(* This is in several parts because one long list literal becomes, in
   coherentpdf.js, an expression nested too deeply for Safari to parse in a web
   worker, where the stack is small. *)
let specs =
  [("-version",
      Arg.Unit (setop Version),
      " Print the cpdf version number");
   ("-summary",
      Arg.Unit (setop Summary),
      "");
   ("-o",
       Arg.String
         (fun name ->
            args.out <- File name;
            spray_outputs := name::!spray_outputs),
       " Set the output file, if appropriate");
   ("-i",
       Arg.String
         (fun s ->
            args.original_filename <- s;
            args.inputs <- (InFile s, "all", "", "", ref false, None)::args.inputs),
       " Add an input file");
   ("-png",
       Arg.String set_input_png,
       " Load from a PNG file, converting to PDF");
   ("-jpeg",
       Arg.String set_input_jpeg,
       " Load from a JPEG file, converting to PDF");
   ("-orient",
       Arg.Unit (fun () -> args.orient <- true),
       " Obey Exif orientation in files given to subsequent -jpeg");
   ("-dpi",
       Arg.String set_dpi,
       " Set resolution for subsequent image files, or auto to use that in the file");
   ("-jpeg2000",
       Arg.String set_input_jpeg2000,
       " Load from a JPEG2000 file, converting to PDF");
   ("-jbig2",
       Arg.String set_input_jbig2,
       " Load from a JBIG2 fragment, converting to PDF");
   ("-jbig2-global",
       Arg.String (fun f -> jbig2_global := Some (Pdfio.bytes_of_string (contents_of_file f))),
       " Load a JBIG2 global stream");
   ("-jbig2-global-clear",
       Arg.Unit (fun () -> jbig2_global := None),
       " Forget any JBIG2 global stream");
   ("-idir",
       Arg.String
         (fun s ->
            let names = sort compare (leafnames_of_dir s) in
            let names =
              if args.idir_only_pdfs then
                option_map
                  (fun x ->
                    if String.length x > 4 && String.lowercase_ascii (String.sub x (String.length x - 4) 4) = ".pdf"
                      then Some x else None)
                  names
              else
                names
            in
              args.inputs <-
                (rev
                  (map
                    (fun n -> (InFile (s ^ Filename.dir_sep ^ n), "all", "", "", ref false, None)) names))
            @ args.inputs),
       " Add a directory of files");
   ("-idir-only-pdfs",
       Arg.Unit (fun () -> args.idir_only_pdfs <- true),
       " Have -idir ignore files not ending in .pdf");
   (* If a password begins with a dash, we allow -pw=<password> too *)
   ("-pw",
       Arg.String anon_fun,
       " Supply a password explicitly -pw=<password>");
   ("-stdin",
       Arg.Unit
         (fun () ->
            if keep (function (StdIn, _, _, _, _, _) -> true | _ -> false) args.inputs = [] then
              args.inputs <- (StdIn, "all", "", "", ref false, None)::args.inputs
            else
              error (Printf.sprintf "Can't use -stdin twice.")),
       " Read input from standard input");
   ("-stdin-owner",
       Arg.String
         (fun o ->
            match args.inputs with
            |  (StdIn, x, u, _, f, g)::t -> args.inputs <- (StdIn, x, u, o, f, g)::t
            | _ -> error "-stdin-owner: must follow -stdin"),
       " Owner password for -stdin");
   ("-stdin-user",
       Arg.String
         (fun u ->
            match args.inputs with
            |  (StdIn, x, _, o, f, g)::t -> args.inputs <- (StdIn, x, u, o, f, g)::t
            | _ -> error "-stdin-user: must follow -stdin"),
       " User password for -stdin");
   ("-stdout",
       Arg.Unit (fun () -> args.out <- Stdout),
       " Send result to standard output");
   ("-error-on-malformed",
       Arg.Set Pdfread.error_on_malformed,
       " Do not try to read malformed files");
   (* Explicitly add a range. Parse it and replace the top input file with the range. *)
   ("-range",
      Arg.String
        (fun spec ->
           args.dashrange <- spec;
           match args.inputs with
             (x, _, c, d, e, f)::more ->
               args.inputs <- (x, spec, c, d, e, f) :: more
           | x -> ()),
      " Explicitly add a range");
   ("-progress",
      Arg.Unit (fun () -> set Cpdfutil.progress),
      " Show progress");
   ("-collate",
      Arg.Unit (fun () -> args.collate <- 1),
      " Collate ranges when merging");
   ("-collate-n",
      Arg.Int (fun n -> args.collate <- n),
      " Collate ranges in multiples when merging");
   ("-revision",
      Arg.Int
        (fun n ->
           if n < 0 then error "Revision number must not be negative" else
             match args.inputs with
               (a, b, c, d, e, _)::more ->
                 args.inputs <- (a, b, c, d, e, Some n) :: more
             | [] ->
                 Pdfe.log "Warning. -revision ignored. Put it after the filename.\n"),
      " Choose revision to read from");
   ("-revisions",
      Arg.Unit (setop Revisions),
      " Print number of revisions");
   ("-change-id",
      Arg.Unit (setop ChangeId),
      " Change the file's /ID tag");
   ("-no-preserve-objstm",
      Arg.Unit (fun () -> args.preserve_objstm <- false),
      " Don't preserve object streams");
   ("-create-objstm",
      Arg.Unit (fun () -> args.create_objstm <- true),
      " Create object streams anew");
   ("-keep-version",
      Arg.Unit (fun () -> args.keepversion <- true),
      " Don't change the version number");
   ("-l",
       Arg.Unit (fun () -> args.linearize <- true),
       " Linearize output file");
   ("-keep-l",
       Arg.Unit (fun () -> args.keeplinearize <- true),
       " Linearize if the input file was linearized");
   ("-cpdflin",
       Arg.String (fun _ -> ()),
       " Deprecated: does nothing. Linearization is built in.");
   ("-recrypt",
       Arg.Unit (fun () -> args.recrypt <- true),
       " Keep this file's encryption when writing");
   ("-raw",
      Arg.Unit (fun () -> args.raw <- true),
      " With -extract-images, write .pnm not .png. With -add-text, do not process text");
   ("-stripped",
      Arg.Unit (fun () -> Pdfe.log "Warning: -stripped is no longer supported, and is ignored. Output is UTF8.\n"),
      " Deprecated: does nothing. Output is UTF8.");
   ("-utf8",
      Arg.Unit (fun () -> ()),
      " Has no effect: UTF8 is the default");
   ("-fast",
      Arg.Unit (fun () -> args.fast <- true),
      " Speed over correctness with malformed documents");
   ("-args",
      Arg.Unit (fun () -> ()),
      " Get arguments from a file.");
   ("-args-json",
      Arg.Unit (fun () -> ()),
      " Get arguments from a JSON file.");
   ("-merge",
       Arg.Unit (setop Merge),
       " Merge a number of files into one");
   ("-retain-numbering",
       Arg.Unit (fun () -> args.retain_numbering <- true),
       " Don't renumber pages when merging");
   ("-merge-add-bookmarks",
       Arg.Unit (fun () -> args.merge_add_bookmarks <- true),
       " Add bookmarks for each file to merged file");
   ("-merge-add-bookmarks-use-titles",
       Arg.Unit (fun () -> args.merge_add_bookmarks_use_titles <- true),
       " Use title of document rather than filename");
   ("-process-struct-trees",
       Arg.Unit (fun () -> args.process_struct_trees <- true),
       " Process structure trees");
   ("-remove-duplicate-fonts",
       Arg.Unit (fun () -> args.remove_duplicate_fonts <- true),
       " Remove duplicate fonts when merging");
   ("-split",
       Arg.Unit (setop Split),
       " Split a file into individual pages");
   ("-chunk",
       Arg.Int
         (fun c ->
            if c > 0
              then args.chunksize <- c
              else error "Negative chunk size invalid"),
       " Set chunk size for -split (default 1)");
   ("-split-bookmarks",
       Arg.Int (fun i -> setop (SplitOnBookmarks i) ()),
       " Split a file at bookmarks at a given level");
   ("-split-max",
       Arg.String
         (fun s ->
            let read_int s' =
              try int_of_string (implode (rev s')) with
                _ -> error (Printf.sprintf "Could not read file size specification %s" s)
            in
            let size =
              match rev (explode (String.uppercase_ascii s)) with
              | 'B'::'I'::'G'::s -> 1024 * 1024 * 1024 * read_int s
              | 'B'::'G'::s -> 1000 * 1000 * 1000 * read_int s
              | 'B'::'I'::'M'::s -> 1024 * 1024 * read_int s
              | 'B'::'M'::s -> 1000 * 1000 * read_int s
              | 'B'::'I'::'K'::s -> 1024 * read_int s
              | 'B'::'K'::s -> 1000 * read_int s
              | s -> read_int s
            in
              setop (SplitMax size) ()),
       " Split a file to files of a given size");
   ("-spray",
       Arg.Unit (setop Spray),
       " Split a file by alternating pages");
   ("-scale-page",
      Arg.String
        (fun s ->
           setop Scale ();
           args.coord <- s),
      " -scale-page \"sx sy\" scales by (sx, sy)");
   ("-scale-to-fit",
      Arg.String
        (fun s ->
           setop ScaleToFit ();
           args.coord <- s),
      " -scale-to-fit \"x y\" scales to page size (x, y)");
   ("-stretch",
      Arg.String
        (fun s ->
           setop Stretch ();
           args.coord <- s),
      " -stretch \"x y\" scales without preserving aspect ratio");
   ("-center-to-fit",
      Arg.String
        (fun s ->
           setop CenterToFit ();
           args.coord <- s),
      " -center-to-fit \"x y\" centers pages on page size (x, y)");
   ("-scale-contents",
      Arg.Float
        (fun f ->
           detect_duplicate_op (ScaleContents f);
           args.op <- Some (ScaleContents f);
           args.position <- Cpdfposition.Diagonal (* Will be center *)),
      "  Scale contents by the given factor");
   ("-scale-to-fit-scale",
      Arg.Float (fun f -> args.scale <- f),
      " -scale-to-fit-scale (1.0 = 100%)");
   ("-scale-to-fit-rotate-clockwise",
      Arg.Unit (fun () -> args.scale_to_fit_rotate <- 90),
      " Prepare for -scale-to-fit by rotating pages");
   ("-scale-to-fit-rotate-anticlockwise",
      Arg.Unit (fun () -> args.scale_to_fit_rotate <- -90),
      " Prepare for -scale-to-fit by rotating pages");
   ("-shift",
      Arg.String
        (fun s ->
           setop Shift ();
           args.coord <- s),
      " -shift \"dx dy\" shifts the chosen pages");
   ("-shift-boxes",
      Arg.String
        (fun s ->
           setop ShiftBoxes ();
           args.coord <- s),
      " -shift-boxes \"dx dy\" shifts boxes on the chosen pages");
   ("-rotate",
       Arg.Int
         (fun i ->
            if i = 0 || i = 90 || i = 180 || i = 270
              then setop (Rotate i) ()
              else error "bad rotation: 0, 90, 180, 270 only"),
       " Set rotation of pages to 0, 90, 180, 270");
   ("-rotateby",
       Arg.Int
         (fun i ->
            if i = 0 || i = 90 || i = 180 || i = 270
              then setop (Rotateby i) ()
              else error "bad rotation: 0, 90, 180, 270 only"),
       " Rotate pages by 90, 180 or 270 degrees");
   ("-rotate-contents",
       Arg.Float (fun f -> setop (RotateContents f) ()),
       " Rotate contents of pages");
   ("-upright",
       Arg.Unit (setop Upright),
       " Make pages upright");
   ("-prerotate",
      Arg.Unit (fun () -> args.prerotate <- true),
      " Calls -upright on pages before modifying them, if required");
   ("-no-warn-rotate",
      Arg.Unit (fun () -> args.no_warn_rotate <- true),
      " Do not warn on pages of PDFs which are not upright");
   ("-hflip",
       Arg.Unit (setop HFlip),
       " Flip pages horizontally");
   ("-vflip",
       Arg.Unit (setop VFlip),
       " Flip pages vertically");
   ("-crop",
       Arg.String
         (fun s ->
            setop Crop ();
            args.rectangle <- s),
       " Crop specified pages (synonym for -cropbox)");
   ("-cropbox",
       Arg.String
         (fun s ->
            setop Crop ();
            args.rectangle <- s),
       " Crop specified pages");
   ("-artbox",
       Arg.String
         (fun s ->
            setop Art ();
            args.rectangle <- s),
       " Set art box for specified pages");
   ("-bleedbox",
       Arg.String
         (fun s ->
            setop Bleed ();
            args.rectangle <- s),
       " Set bleed box for specified pages");
   ("-trimbox",
       Arg.String
         (fun s ->
            setop Trim ();
            args.rectangle <- s),
       " Set trim box for specified pages");
   ("-hard-box",
       Arg.String
         (fun box ->
            detect_duplicate_op (HardBox box);
            args.op <- Some (HardBox box)),
       " Hard crop specified pages to the given box");
   ("-show-boxes",
       Arg.Unit (setop ShowBoxes),
       " Show boxes by adding rectangles to pages");
   ("-trim-marks",
       Arg.Unit (setop TrimMarks),
       " Add trim marks");
   ("-remove-crop",
       Arg.Unit (setop RemoveCrop),
       " Remove cropping on specified pages");
   ("-remove-cropbox",
       Arg.Unit (setop RemoveCrop),
       " Synonym for -remove-crop");
   ("-remove-trimbox",
       Arg.Unit (setop RemoveTrim),
       " Remove trim box on specified pages");
   ("-remove-bleedbox",
       Arg.Unit (setop RemoveBleed),
       " Remove bleed box on specified pages");
   ("-remove-artbox",
       Arg.Unit (setop RemoveArt),
       " Remove art box on specified pages");
   ("-frombox",
      Arg.String
        (fun s ->
           detect_duplicate_op CopyBox;
           args.op <- Some CopyBox;
           args.frombox <- Some s),
      " Set box to copy from");
   ("-tobox", Arg.String (fun s -> args.tobox <- Some s), " Set box to copy to");
   ("-mediabox-if-missing",
    Arg.Unit (fun () -> args.mediabox_if_missing <- true),
    " If copy from box missing, substitute media box");
   ("-mediabox",
       Arg.String
         (fun s ->
            setop MediaBox ();
            args.rectangle <- s),
       " Set media box on specified pages");
   ("-user-units",
       Arg.Float (fun f -> setop (UserUnits f) ()),
       " Set user units on specified pages");
   ("-encrypt",
       Arg.Unit (fun () -> encrypt_to_collect := 3),
       " Encrypt a document");
   ("-decrypt",
      Arg.Unit (setop Decrypt),
      " Decrypt a file");
   ("-decrypt-force",
      Arg.Unit (fun () -> args.debugforce <- true),
      " Decrypt a file even without password");
   ("-no-edit", Arg.Unit (fun () -> args.no_edit <- true) , " No edits");
   ("-no-print", Arg.Unit (fun () -> args.no_print <- true), " No printing");
   ("-no-copy", Arg.Unit (fun () -> args.no_copy <- true), " No copying");
   ("-no-annot", Arg.Unit (fun () -> args.no_annot <- true), " No annotations");
   ("-no-forms", Arg.Unit (fun () -> args.no_forms <- true), " No forms");
   ("-no-extract", Arg.Unit (fun () -> args.no_extract <- true), " No extracting");
   ("-no-assemble", Arg.Unit (fun () -> args.no_assemble <- true), " No assembling");
   ("-no-hq-print", Arg.Unit (fun () -> args.no_hq_print <- true), " No high quality printing");
   ("-no-encrypt-metadata",
       Arg.Unit (fun () -> args.encrypt_metadata <- false),
       " Don't encrypt metadata (AES only)");
   ("-decompress",
       Arg.Unit (setop Decompress),
       " Decompress");
   ("-just-content",
       Arg.Unit (fun () -> args.decompress_just_content <- true),
       " Decompress just content streams");
   ("-compress",
       Arg.Unit (setop Compress),
       " Compress streams, leaving metadata alone")] @
  [("-list-bookmarks",
      Arg.Unit (setop ListBookmarks),
      " List Bookmarks");
   ("-list-bookmarks-json",
      Arg.Unit
        (fun () ->
           setop ListBookmarks ();
           args.format_json <- true),
      " List Bookmarks in JSON format");
   ("-preserve-actions",
      Arg.Unit (fun () -> args.preserve_actions <- true),
      " Preserve actions when listing bookmarks");
   ("-remove-bookmarks",
      Arg.Unit (setop RemoveBookmarks),
      " Remove bookmarks from a file");
   ("-add-bookmarks",
      Arg.String (fun s -> setop (AddBookmarks s) ()),
      " Add bookmarks from the given file");
   ("-add-bookmarks-json",
      Arg.String
        (fun s ->
           setop (AddBookmarks s) ();
           args.format_json <- true),
      " Add bookmarks from the given file in JSON format");
   ("-bookmarks-open-to-level",
      Arg.Int
        (fun l ->
           detect_duplicate_op (BookmarksOpenToLevel l);
           args.op <- Some (BookmarksOpenToLevel l)),
      " Open bookmarks to this level (0 = all closed)");
   ("-presentation",
      Arg.Unit (setop Presentation),
      " Make a presentation");
   ("-trans",
      Arg.String (fun s -> args.transition <- Some s),
      " Set the transition method for -presentation");
   ("-duration",
      Arg.Float (fun f -> args.duration <- Some f),
      " Set the display duration for -presentation");
   ("-vertical",
      Arg.Unit (fun () -> args.horizontal <- false),
      " Set dimension for Split and Blinds styles");
   ("-outward",
      Arg.Unit (fun () -> args.inward <- false),
      " Set direction for Split and Box styles");
   ("-direction",
      Arg.Int
        (fun i ->
           args.direction <-
             match i with
             | 0 | 90 | 180 | 270 | 315 -> i
             | _ -> error "Bad direction. Must be 0, 90, 180, 270, 315"),
      " Set direction for Wipe and Glitter styles");
   ("-effect-duration",
      Arg.Float (fun f -> args.effect_duration <- f),
      " Set the effect duration in seconds");
   ("-stamp-on",
      Arg.String
        (fun f ->
           setop (StampOn f) ();
           (* Due to an earlier bad decision (default position), we have this nasty hack *)
           if args.position = Cpdfposition.TopLeft (100., 100.) then args.position <- Cpdfposition.BottomLeft (0., 0.)),
      " Stamp a file on some pages of another");
   ("-stamp-under",
      Arg.String
        (fun f ->
           setop (StampUnder f) ();
           if args.position = Cpdfposition.TopLeft (100., 100.) then args.position <- Cpdfposition.BottomLeft (0., 0.)),
      " Stamp a file under some pages of another");
   ("-scale-stamp-to-fit",
      Arg.Unit (fun () -> args.scale_stamp_to_fit <- true),
      " Scale the stamp to fit the page");
   ("-combine-pages",
      Arg.String (fun f -> setop (CombinePages f) ()),
      " Combine two files by merging individual pages");
   ("-add-text",
      Arg.String (fun s -> setop (AddText s) ()),
      " Superimpose text on the given range of pages");
   ("-remove-text",
      Arg.Unit (setop RemoveText),
      " Remove text previously added by cpdf");
   ("-add-rectangle",
      Arg.String
        (fun s ->
           setop AddRectangle ();
           args.coord <- s),
      " Add a rectangle to the page");
   ("-bates",
      Arg.Int (fun n -> args.bates <- n),
      " Set the base bates number");
   (* Calculate -bates automatically so that n is applied to the first page in the range *)
   ("-bates-at-range",
      Arg.Int
        (fun n ->
           let first_page =
             let range = Cpdfpagespec.parse_pagespec_without_pdf (get_pagespec ()) in
               fold_left min max_int range
           in
             args.bates <- n + 1 - first_page),
      " Set the base bates number at first page in range");
   ("-bates-pad-to",
      Arg.Int (fun n -> args.batespad <- Some n),
      " Pad the bates number with leading zeroes to width");
   ("-font",
      Arg.String Cpdfdrawcontrol.setfont,
      " Set the font");
   ("-font-size",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             if f > 0. then Cpdfdrawcontrol.fontsize := f else error "Negative font size specified"),
      " Set the font size");
   ("-load-ttf",
      Arg.String Cpdfdrawcontrol.loadttf,
      " Use a TrueType font");
   ("-embed-std14",
      Arg.String (fun s -> Cpdfdrawcontrol.embedstd14 := Some s),
      " Embed standard 14 fonts");
   ("-no-kern",
      Arg.Unit (fun () -> Cpdfembed.do_kern := false),
      " Do not kern text");
   ("-color",
      Arg.String (fun s -> args.color <- Cpdfdrawcontrol.parse_colour s),
      " Set the color");
   ("-redact-outline-color",
      Arg.String (fun s -> args.redaction_annotation_outline_color <- Cpdfdrawcontrol.parse_colour s),
      " Set redaction annotation outline color");
   ("-redact-color",
      Arg.String (fun s -> args.redaction_annotation_fill_color <- Cpdfdrawcontrol.parse_colour s),
      " Set redaction annotation main color");
   ("-redact-text-color",
      Arg.String (fun s -> args.redaction_annotation_text_color <- Cpdfdrawcontrol.parse_colour s),
      " Set redaction annotation text color");
   ("-opacity",
      Arg.Float (fun o -> args.opacity <- o),
      " Set the text opacity");
   ("-outline",
      Arg.Unit (fun () -> args.outline <- true),
      " Use outline mode for text");
   ("-linewidth",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             if f > 0. then args.linewidth <- f else error "Negative line width specified"),
      " Set line width for outline text");
   ("-pos-center",
      Arg.String
        (fun s ->
           let x, y = Cpdfcoord.parse_coordinate empty s in
             args.position <- Cpdfposition.PosCentre (x, y)),
      " Set position relative to center of baseline");
   ("-pos-left",
      Arg.String
        (fun s ->
           let x, y = Cpdfcoord.parse_coordinate empty s in
             args.position <- Cpdfposition.PosLeft (x, y)),
      " Set position relative to left of baseline");
   ("-pos-right",
      Arg.String
        (fun s ->
           let x, y = Cpdfcoord.parse_coordinate empty s in
             args.position <- Cpdfposition.PosRight (x, y)),
      " Set position relative to right of baseline");
   ("-top",
      Arg.String
        (fun n ->
           args.position <- Cpdfposition.Top (Cpdfcoord.parse_single_number empty n);
           args.justification <- Cpdfutil.CentreJustify),
      " Set position relative to center top of page");
   ("-topleft",
      Arg.String
        (fun n ->
           let coord =
             match Cpdfcoord.parse_coordinate empty n with
             | (a, b) -> Cpdfposition.TopLeft (a, b)
             | exception _ ->
                 let x = Cpdfcoord.parse_single_number empty n in
                   Cpdfposition.TopLeft (x, x)
           in
             args.position <- coord;
             args.justification <- Cpdfutil.LeftJustify),
      " Set position relative to top left of page");
   ("-topright",
      Arg.String
        (fun n ->
           let coord =
             match Cpdfcoord.parse_coordinate empty n with
             | (a, b) -> Cpdfposition.TopRight (a, b)
             | exception _ ->
                 let x = Cpdfcoord.parse_single_number empty n in
                   Cpdfposition.TopRight (x, x)
           in
             args.position <- coord;
             args.justification <- Cpdfutil.RightJustify),
      " Set position relative to top right of page");
   ("-left",
      Arg.String
        (fun n ->
           args.position <- Cpdfposition.Left (Cpdfcoord.parse_single_number empty n);
           args.justification <- Cpdfutil.LeftJustify),
      " Set position relative to center left of page");
   ("-bottomleft",
      Arg.String
        (fun n ->
           let coord =
             match Cpdfcoord.parse_coordinate empty n with
             | (a, b) -> Cpdfposition.BottomLeft (a, b)
             | exception _ ->
                 let x = Cpdfcoord.parse_single_number empty n in
                   Cpdfposition.BottomLeft (x, x)
           in
             args.position <- coord;
             args.justification <- Cpdfutil.LeftJustify),
      " Set position relative to bottom left of page");
   ("-bottom",
      Arg.String
        (fun n ->
           args.position <- Cpdfposition.Bottom (Cpdfcoord.parse_single_number empty n);
           args.justification <- Cpdfutil.CentreJustify),
      " Set position relative to center bottom of page");
   ("-bottomright",
      Arg.String
        (fun n ->
           let coord =
             match Cpdfcoord.parse_coordinate empty n with
             | (a, b) -> Cpdfposition.BottomRight (a, b)
             | exception _ ->
                 let x = Cpdfcoord.parse_single_number empty n in
                   Cpdfposition.BottomRight (x, x)
           in
             args.position <- coord;
             args.justification <- Cpdfutil.RightJustify),
      " Set position relative to bottom right of page");
   ("-right",
      Arg.String
        (fun n ->
           args.position <- Cpdfposition.Right (Cpdfcoord.parse_single_number empty n);
           args.justification <- Cpdfutil.RightJustify),
      " Set position relative to center right of page");
   ("-diagonal",
      Arg.Unit
        (fun () ->
           args.position <- Cpdfposition.Diagonal;
           args.justification <- Cpdfutil.CentreJustify),
      " Place text diagonally across page");
   ("-reverse-diagonal",
      Arg.Unit
        (fun () ->
           args.position <- Cpdfposition.ReverseDiagonal;
           args.justification <- Cpdfutil.CentreJustify),
      " Place text diagonally across page from top left");
   ("-center",
      Arg.Unit
        (fun () ->
           args.position <- Cpdfposition.Centre;
           args.justification <- Cpdfutil.CentreJustify),
      " Place text in the center of the page");
   ("-justify-left",
      Arg.Unit (fun () -> args.justification <- Cpdfutil.LeftJustify),
      " Justify multiline text left");
   ("-justify-right",
      Arg.Unit (fun () -> args.justification <- Cpdfutil.RightJustify),
      " Justify multiline text right");
   ("-justify-center",
      Arg.Unit (fun () -> args.justification <- Cpdfutil.CentreJustify),
      " Justify multiline text center");
   ("-underneath",
      Arg.Unit (fun () -> args.underneath <- true),
      " Text stamp is underneath content");
   ("-line-spacing",
      Arg.Float (fun f -> args.linespacing <- f),
      " Line spacing (1 is normal)");
   ("-midline",
      Arg.Unit (fun () -> args.midline <- true),
      " Adjust text to midline rather than baseline");
   ("-topline",
      Arg.Unit (fun () -> args.topline <- true),
      " Adjust text to topline rather than baseline");
   ("-relative-to-cropbox",
      Arg.Unit (fun () -> args.relative_to_box <- "/CropBox"),
      " Add relative to Crop Box not Media Box");
   ("-relative-to-trimbox",
      Arg.Unit (fun () -> args.relative_to_box <- "/TrimBox"),
      " Add relative to Trim Box not Media Box");
   ("-relative-to-artbox",
      Arg.Unit (fun () -> args.relative_to_box <- "/ArtBox"),
      " Add relative to Art Box not Media Box");
   ("-relative-to-bleedbox",
      Arg.Unit (fun () -> args.relative_to_box <- "/BleedBox"),
      " Add relative to Bleed Box not Media Box");
   ("-embed-missing-fonts",
      Arg.Unit (setop EmbedMissingFonts),
      " Embed missing fonts by calling gs");
   ("-twoup",
      Arg.Unit (setop TwoUp),
      " Put 2 pages onto one");
   ("-twoup-stack",
      Arg.Unit (setop TwoUpStack),
      " Stack 2 pages onto one twice the size");
   ("-impose",
      Arg.String
        (fun s ->
           setop (Impose true) ();
           args.coord <- s),
      " Impose onto given page size");
   ("-impose-xy",
      Arg.String
        (fun s ->
           setop (Impose false) ();
           args.coord <- s),
      " Impose x by y (zero means unlimited)");
   ("-impose-columns",
      Arg.Unit (fun () -> args.impose_columns <- true),
      " Impose in columns rather than rows");
   ("-impose-rtl",
      Arg.Unit (fun () -> args.impose_rtl <- true),
      " Impose right-to-left");
   ("-impose-btt",
      Arg.Unit (fun () -> args.impose_btt <- true),
      " Impose bottom-to-top");
   ("-impose-margin",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             args.impose_margin <- f),
      " Add margin around whole imposed page");
   ("-impose-spacing",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             args.impose_spacing <- f),
      " Add spacing around each imposed page");
   ("-impose-linewidth",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             if f > 0. then args.impose_linewidth <- f else error "Negative impose line width specified" ),
      " Imposition divider line width (0=none)");
   ("-chop",
      Arg.String
        (fun s ->
           let x, y = Cpdfcoord.parse_coordinate empty s in
           setop (Chop (int_of_float x, int_of_float y)) ()),
      " Chop x by y");
   ("-chop-h",
      Arg.String (fun y -> setop (ChopHV (true, Cpdfcoord.parse_single_number (Pdf.empty ()) y)) ()),
      " Chop horizontally");
   ("-chop-v",
      Arg.String (fun x -> setop (ChopHV (false, Cpdfcoord.parse_single_number (Pdf.empty ()) x)) ()),
      " Chop vertically");
   ("-chop-columns",
      Arg.Unit (fun () -> args.impose_columns <- true),
      " Chop in columns rather than rows");
   ("-chop-rtl",
      Arg.Unit (fun () -> args.impose_rtl <- true),
      " Chop right-to-left");
   ("-chop-btt",
      Arg.Unit (fun () -> args.impose_btt <- true),
      " Chop bottom-to-top");
   ("-pad-before",
      Arg.Unit (setop PadBefore),
      " Add a blank page before the given pages");
   ("-pad-after",
      Arg.Unit (setop PadAfter),
      " Add a blank page after the given pages");
   ("-pad-every",
      Arg.Int
        (fun i ->
           detect_duplicate_op (PadEvery i);
           if i > 0 then
             args.op <- Some (PadEvery i)
           else
             error "PadEvery: must be > 0"),
      " Add a blank page after every n pages");
   ("-pad-with",
      Arg.String (fun filename -> args.padwith <- Some filename),
      " Use a given PDF instead of a blank page");
   ("-pad-multiple",
      Arg.Int
        (fun i ->
           detect_duplicate_op (PadMultiple i);
           args.op <- Some (PadMultiple i)),
      " Pad the document to a multiple of n pages");
   ("-pad-multiple-before",
      Arg.Int
        (fun i ->
           detect_duplicate_op (PadMultipleBefore i);
           args.op <- Some (PadMultipleBefore i)),
      " Pad the document at beginning to a multiple of n pages");
   ("-list-annotations",
      Arg.Unit (setop ListAnnotations),
      " List annotations");
   ("-list-annotations-json",
      Arg.Unit
        (fun () ->
           setop ListAnnotations ();
           args.format_json <- true),
      " List annotations in JSON format");
   ("-copy-annotations",
      Arg.String (fun s -> setop (CopyAnnotations s) ()),
      " Copy annotations from given file");
   ("-remove-annotations",
      Arg.Unit (setop RemoveAnnotations),
      " Remove annotations");
   ("-set-annotations",
      Arg.String (fun s -> setop (SetAnnotations s) ()),
      " Set annotations from JSON file");
   ("-list-fonts",
       Arg.Unit (setop Fonts),
       " Output font list");
   ("-list-fonts-json",
       Arg.Unit
         (fun () ->
            setop Fonts ();
            args.format_json <- true),
       " Output font list in JSON format");
   ("-info",
       Arg.Unit (setop Info),
       " Output file information");
   ("-info-json",
       Arg.Unit
         (fun () ->
            setop Info ();
            args.format_json <- true),
       " Output file information in JSON format");
   ("-page-info",
       Arg.Unit (setop PageInfo),
       " Output page information");
   ("-page-info-json",
       Arg.Unit
         (fun () ->
            setop PageInfo ();
            args.format_json <- true),
       " Output page information in JSON format");
   ("-set-author",
       Arg.String (fun s -> setop (SetAuthor s) ()),
       " Set Author");
   ("-set-title",
      Arg.String (fun s ->  setop (SetTitle s) ()),
      " Set Title");
   ("-set-subject",
      Arg.String (fun s -> setop (SetSubject s) ()),
      " Set Subject");
   ("-set-keywords",
      Arg.String (fun s -> setop (SetKeywords s) ()),
      " Set Keywords");
   ("-set-create",
      Arg.String (fun s -> setop (SetCreate s) ()),
      " Set Creation date")] @
  [("-set-modify",
      Arg.String (fun s -> setop (SetModify s) ()),
      " Set Modification date");
   ("-set-creator",
      Arg.String (fun s -> setop (SetCreator s) ()),
      " Set Creator");
   ("-set-producer",
      Arg.String (fun s -> setop (SetProducer s) ()),
      " Set Producer");
   ("-set-trapped",
      Arg.Unit (setop SetTrapped),
      " Mark as trapped");
   ("-set-untrapped",
      Arg.Unit (setop SetUntrapped),
      " Mark as not trapped");
   ("-also-set-xmp",
      Arg.Unit (fun () -> args.alsosetxml <- true),
      " Also set XMP metadata");
   ("-also-set-or-create-xmp",
      Arg.Unit (fun () -> args.createxml <- true),
      " Also set XMP metadata, creating it if absent");
   ("-just-set-xmp",
      Arg.Unit (fun () -> args.justsetxml <- true),
      " Just set XMP metadata, not old-fashioned metadata");
   ("-create-metadata",
      Arg.Unit (setop CreateMetadata),
      " Create XMP metadata from scratch.");
   ("-set-page-layout",
      Arg.String (fun s -> setop (SetPageLayout s) ()),
      " Set page layout upon document opening");
   ("-set-page-mode",
      Arg.String (fun s -> setop (SetPageMode s) ()),
      " Set page mode upon document opening");
   ("-set-non-full-screen-page-mode",
      Arg.String (fun s -> setop (SetNonFullScreenPageMode s) ()),
      " Set non full screen page mode if page mode is FullScreen");
   ("-open-at-page",
      Arg.String
        (fun n ->
           detect_duplicate_op (OpenAtPage n);
           args.op <- Some (OpenAtPage n)),
      " Set initial page");
   ("-open-at-page-fit",
      Arg.String
        (fun n ->
           detect_duplicate_op (OpenAtPageFit n);
           args.op <- Some (OpenAtPageFit n)),
      " Set initial page, scaling to fit");
   ("-open-at-page-custom",
      Arg.String
        (fun n ->
           detect_duplicate_op (OpenAtPageCustom n);
           args.op <- Some (OpenAtPageCustom n)),
      " Set initial page, with custom scaling");
   ("-set-metadata",
      Arg.String (fun s -> setop (SetMetadata s) ()),
      " Set metadata to the contents of a file");
   ("-print-metadata",
       Arg.Unit (setop Metadata),
       " Output metadata information");
   ("-remove-metadata",
       Arg.Unit (setop (RemoveMetadata false)),
       " Remove document metadata");
   ("-remove-all-metadata",
       Arg.Unit (setop (RemoveMetadata true)),
       " Remove document metadata on all objects");
   ("-extract-all-metadata",
       Arg.Unit (setop ExtractMetadata),
       " Extract all document metadata to file");
   ("-set-metadata-date",
       Arg.String
         (fun d ->
            detect_duplicate_op (SetMetadataDate d);
            args.op <- Some (SetMetadataDate d)),
       " Set the XMP metadata date property");
   ("-hide-toolbar",
      Arg.String
        (fun b ->
           try setop (HideToolbar (bool_of_string b)) () with
             _ -> error "HideToolBar: must use true or false"),
      " Hide the viewer's toolbar");
   ("-hide-menubar",
      Arg.String
        (fun b ->
           try setop (HideMenubar (bool_of_string b)) () with
             _ -> error "HideMenuBar: must use true or false"),
      " Hide the viewer's menubar");
   ("-hide-window-ui",
      Arg.String
        (fun b ->
           try setop (HideWindowUI (bool_of_string b)) () with
             _ -> error "HideWindowUI: must use true or false"),
      " Hide the viewer's scroll bars etc.");
   ("-fit-window",
      Arg.String
        (fun b ->
           try setop (FitWindow (bool_of_string b)) () with
             _ -> error "FitWindow: must use true or false"),
      " Resize document's window to fit size of page");
   ("-center-window",
      Arg.String
        (fun b ->
           try setop (CenterWindow (bool_of_string b)) () with
             _ -> error "CenterWindow: must use true or false"),
      " Position window in the center of screen");
   ("-display-doc-title",
      Arg.String
        (fun b ->
           try setop (DisplayDocTitle (bool_of_string b)) () with
             _ -> error "DisplayDocTitle: must use true or false"),
      " Display document's title in the title bar");
   ("-set-language",
      Arg.String (fun s -> setop (SetLanguage s) ()),
      " Set the document's language");
   ("-pages",
      Arg.Unit (setop CountPages),
      " Count pages");
   ("-list-attached-files",
      Arg.Unit (setop ListAttachedFiles),
      " List attached files");
   ("-attach-files-json",
      Arg.String (fun s -> setop (AddAttachedFilesJSON s) ()),
      " Add document-level attached files from JSON");
   ("-include-data",
      Arg.Unit (fun () -> args.include_data <- true),
      " Include file data when listing attachments as JSON");
   ("-dump-attachments",
      Arg.Unit (setop DumpAttachedFiles),
      " Dump attachments to disk");
   ("-attach-file",
      Arg.String
        (fun s ->
           let a = {ofilename = s; odescription = None; orelationship = None} in
             match args.op with
             | Some (AttachFile t) -> args.op <- Some (AttachFile (a::t))
             | None -> setop (AttachFile [a]) ()
             | Some _ -> detect_duplicate_op (AttachFile [a])),
      " Attach a file");
   ("-afd",
      Arg.String
        (fun s ->
           match args.op with
           | Some (AttachFile (h::_)) -> h.odescription <- Some s
           | _ -> error "No attachment to add description for. Must specify attachment first."),
      " Add description to attached file");
   ("-afr",
      Arg.String
        (fun s ->
           match args.op with
           | Some (AttachFile (h::_)) -> h.orelationship <- Some s
           | _ -> error "No attachment to add relationship for. Must specify attachement first."),
      " Add relationship to attached file");
   ("-to-page",
      Arg.String (fun s -> args.topage <- Some s),
      " Attach file to given page instead of document");
   ("-remove-files",
      Arg.Unit (setop RemoveAttachedFiles),
      " Remove embedded attached document-level files");
   ("-list-images",
      Arg.Unit (setop ListImages),
      " List images");
   ("-list-images-json",
      Arg.Unit
        (fun () ->
           setop ListImages ();
           args.format_json <- true),
      " List images in JSON format");
   ("-list-images-used",
      Arg.Unit (fun () -> setop (ImageResolution max_float) ()),
      " List images at point of use");
   ("-list-images-used-json",
      Arg.Unit (fun () -> args.format_json <- true; setop (ImageResolution max_float) ()),
      " List images at point of use in JSON format");
   ("-image-resolution",
      Arg.Float setimageresolution,
      " List images at point of use under a given dpi");
   ("-image-resolution-json",
      Arg.Float (fun f -> setimageresolution f; args.format_json <- true),
      " List images at point of use under a given dpi");
   ("-inline",
      Arg.Unit (fun () -> args.inline <- true),
      " Include inline images");
   ("-copy-font",
      Arg.String
        (fun s ->
           detect_duplicate_op (CopyFont s);
           args.op <- Some (CopyFont s)),
      " Copy a named font");
   ("-copy-font-page",
      Arg.Int (fun i -> args.copyfontpage <- i),
      " Set the page a copied font is drawn from");
   ("-copy-font-name",
      Arg.String (fun s -> args.copyfontname <- Some s),
      " Set the name of the font to copy");
   ("-remove-fonts",
      Arg.Unit (setop RemoveFonts),
      " Remove embedded fonts");
   ("-missing-fonts",
      Arg.Unit (setop MissingFonts),
      " List missing fonts");
   ("-remove-id",
      Arg.Unit (setop RemoveId),
      " Remove the file's /ID tag");
   ("-draft",
      Arg.Unit (setop Draft),
      " Remove images from the file");
   ("-draft-remove-only",
      Arg.String (fun s -> args.removeonly <- Some s),
      " Only remove named image");
   ("-boxes",
      Arg.Unit (fun () -> args.boxes <- true),
      " Add crossed boxes to -draft option");
   ("-remove-all-text",
      Arg.Unit (setop RemoveAllText),
      " Remove all text");
   ("-blacktext",
      Arg.Unit (setop BlackText),
      " Blacken document text");
   ("-blacklines",
      Arg.Unit (setop BlackLines),
      " Blacken lines in document");
   ("-blackfills",
      Arg.Unit (setop BlackFills),
      " Blacken fills in document");
   ("-thinlines",
       Arg.String (fun s -> setop (ThinLines (Cpdfcoord.parse_single_number empty s)) ()),
       " Set minimum line thickness to the given width");
   ("-remove-clipping",
      Arg.Unit (setop RemoveClipping),
      " Remove clipping paths");
   ("-join-content-streams",
      Arg.Unit (setop JoinContentStreams),
      " Join each page's content streams into one");
   ("-clean",
       Arg.Unit (setop Clean),
       " Garbage-collect a file");
   ("-set-version",
      Arg.Int (fun i -> setop (SetVersion i) ()),
      " Set PDF version number");
   ("-copy-id-from",
      Arg.String (fun s -> setop (CopyId s) ()),
      " Copy one file's ID tag to another");
   ("-print-page-labels",
      Arg.Unit (setop PrintPageLabels),
      " Print page labels");
   ("-print-page-labels-json",
      Arg.Unit
        (fun () ->
           setop PrintPageLabels ();
           args.format_json <- true),
      " Print page labels in JSON format");
   ("-remove-page-labels",
      Arg.Unit (setop RemovePageLabels),
      " Remove page labels");
   ("-add-page-labels",
      Arg.Unit (setop AddPageLabels),
      " Add or replace page labels");
   ("-add-page-labels-json",
      Arg.String (fun s -> setop (AddPageLabelsJSON s) ()),
      " Add or replace page labels from JSON");
   ("-label-style",
      Arg.String
        (fun s ->
           let style =
             match s with
             | "DecimalArabic" -> Pdfpagelabels.DecimalArabic
             | "UppercaseRoman" -> Pdfpagelabels.UppercaseRoman
             | "LowercaseRoman" -> Pdfpagelabels.LowercaseRoman
             | "UppercaseLetters" -> Pdfpagelabels.UppercaseLetters
             | "LowercaseLetters" -> Pdfpagelabels.LowercaseLetters
             | "NoLabelPrefixOnly" -> Pdfpagelabels.NoLabelPrefixOnly
             | _ -> error ("Unknown label style " ^ s)
           in
             args.labelstyle <- style),
      " Set label style (default DecimalArabic)");
   ("-label-prefix",
      Arg.String (fun s -> args.labelprefix <- Some s),
      " Set label prefix (default none)");
   ("-label-startval",
      Arg.Int (fun i -> args.labelstartval <- i),
      " Set label start value (default 1)");
   ("-labels-progress",
      Arg.Unit (fun () -> args.labelsprogress <- true),
      " Label start value progresses with multiple ranges");
   ("-remove-dict-entry",
    Arg.String
      (fun s ->
         detect_duplicate_op (RemoveDictEntry s);
         args.op <- Some (RemoveDictEntry s)),
    " Remove an entry from all dictionaries");
   ("-replace-dict-entry",
    Arg.String (fun s -> setop (ReplaceDictEntry s) ()),
    " Remove an entry from all dictionaries");
   ("-replace-dict-entry-value",
    Arg.String
      (fun s ->
         try
           let pdfobj = pdf_or_json s in
             args.replace_dict_entry_value <- pdfobj
         with
           e -> error (Printf.sprintf "Failed to parse replacement value: %s\n" (Printexc.to_string e))),
    " Replacement value for -replace-dict-entry");
   ("-dict-entry-search",
    Arg.String
      (fun s ->
         try
           let pdfobj = pdf_or_json s in
             args.dict_entry_search <- Some pdfobj
         with
           e -> error (Printf.sprintf "Failed to parse search term: %s\n" (Printexc.to_string e))),
    " Search string for -remove-dict-entry and -replace-dict-entry");
   ("-print-dict-entry",
    Arg.String (fun s -> setop (PrintDictEntry s) ()),
    " Print dictionary values of a given key");
   ("-producer",
    Arg.String (fun s -> args.producer <- Some s),
    " Change the /Producer entry in the /Info dictionary");
   ("-creator",
    Arg.String (fun s -> args.creator <- Some s),
    " Change the /Creator entry in the /Info dictionary");
   ("-list-spot-colors",
    Arg.Unit (setop ListSpotColours),
    " List spot colors");
   ("-remove-spot-color",
    Arg.String (fun s -> setop (RemoveSpotColour s) ()),
    " Remove a spot color, given its name");
   ("-create-pdf",
    Arg.Unit (setop CreatePDF),
    " Create a new PDF");
   ("-create-pdf-ua-1",
    Arg.String (fun s -> args.subformat <- Some Cpdfua.PDFUA1; args.title <- Some s; setop CreatePDF ()),
    " Create a new PDF/UA-1 with the given title");
   ("-create-pdf-ua-2",
    Arg.String (fun s -> args.subformat <- Some Cpdfua.PDFUA2; args.title <- Some s; setop CreatePDF ()),
    " Create a new PDF/UA-2 with the given title");
   ("-create-pdf-pages",
    Arg.Int (fun i -> args.createpdf_pages <- i),
    " Number of pages for new PDF");
   ("-create-pdf-papersize",
    Arg.String
      (fun s ->
         args.createpdf_pagesize <-
           let w, h = Cpdfcoord.parse_coordinate (Pdf.empty ()) s in
           Pdfpaper.make Pdfunits.PdfPoint w h),
    " Paper size for new PDF");
   ("-prepend-content",
    Arg.String (fun s -> args.op <- Some (Prepend s)),
    " Prepend content to page");
   ("-postpend-content",
    Arg.String (fun s -> args.op <- Some (Postpend s)),
    " Postpend content to page");
   ("-gs",
    Arg.String (fun s -> Cpdfutil.check_injectible s; args.path_to_ghostscript <- s),
    " Path to gs executable");
   ("-gs-malformed",
    Arg.Unit (fun () -> args.gs_malformed <- true),
    " Also try to reconstruct malformed files with gs");
   ("-gs-quiet",
    Arg.Unit (fun () -> args.gs_quiet <- true),
    " Make gs go into quiet mode");
   ("-gs-malformed-force",
     Arg.Unit
       (fun () ->
          Pdfe.log "Command line must be of exactly the form\ncpdf <infile> -gs <path> -gs-malformed-force -o <outfile>\n";
          exit 1),
     " See manual for usage.");
   ("-im",
    Arg.String
      (fun p ->
         Cpdfutil.check_injectible p;
         args.path_to_im <- p),
    " Path to magick executable");
   ("-p2p",
     Arg.String
       (fun p ->
          Cpdfutil.check_injectible p;
          args.path_to_p2p <- p),
     " Path to pnmtopng executable");
   ("-extract-images",
     Arg.Unit (setop ExtractImages),
     " Extract images to file");
   ("-extract-single-image",
     Arg.Int (fun i -> setop (ExtractSingleImage i) ()),
     " Extract images to file");
   ("-dedup",
     Arg.Unit (fun () -> args.dedup <- true),
     " Deduplicate extracted images fully");
   ("-dedup-perpage",
     Arg.Unit (fun () -> args.dedup_per_page <- true),
     " Deduplicate extracted images per page only");
   ("-merge-masks",
     Arg.Unit (fun () -> args.merge_masks <- true),
     " Merge images and their soft masks");
   ("-process-images",
     Arg.Unit (setop ProcessImages),
     " Process images within PDF")] @
  [("-process-images-info",
     Arg.Unit (fun () -> set Cpdfimage.debug_image_processing),
     " Show info when processing images");
   ("-process-images-force",
     Arg.Unit (fun () -> args.process_images_force <- true),
     " Force reprocessing even when size increases");
   ("-jbig2enc",
     Arg.String
       (fun p ->
          Cpdfutil.check_injectible p;
          args.path_to_jbig2enc <- p),
     " Path to jbig2enc executable");
   ("-jbig2dec",
     Arg.String
       (fun p ->
          Cpdfutil.check_injectible p;
          args.path_to_jbig2dec <- p),
     " Path to jbig2dec executable");
   ("-jpeg-to-jpeg",
     Arg.Float (fun q -> args.jpegquality <- q),
     " Set JPEG quality for existing JPEGs");
   ("-jpeg-to-jpeg-scale",
     Arg.Float (fun q -> args.jpegtojpegscale <- q),
     " Set the percentage scale for -jpeg-to-jpeg");
   ("-jpeg-to-jpeg-dpi",
     Arg.Float (fun q -> args.jpegtojpegdpi <- q),
     " Set the DPI target for -jpeg-to-jpeg");
   ("-lossless-to-jpeg",
     Arg.Float (fun q -> args.jpegqualitylossless <- q),
     " Set JPEG quality for existing lossless images");
   ("-lossless-to-jpeg2000",
     Arg.Float setjpeg2000qualitylossless,
     " Set JPEG2000 quality for existing lossless images");
   ("-jpeg2000-to-jpeg2000",
     Arg.Float (fun x -> setjpeg2000qualitylossless ~-.x),
     " Set JPEG2000 quality for existing lossless images");
   ("-1bpp-method",
     Arg.String (fun m -> args.onebppmethod <- m),
     " Set 1bpp compression method for existing images");
   ("-jbig2-lossy-threshold",
     Arg.Float (fun f -> args.jbig2_lossy_threshold <- f),
     " Set jbig2enc lossy threshold");
   ("-pixel-threshold",
     Arg.Int (fun i -> args.pixel_threshold <- i),
     " Only process images with more pixels than this");
   ("-length-threshold",
     Arg.Int (fun i -> args.length_threshold <- i),
     " Only process images with data longer than this");
   ("-percentage-threshold",
     Arg.Float (fun i -> args.percentage_threshold <- i),
     " Only substitute lossy image when smaller than this");
   ("-dpi-threshold",
     Arg.Float (fun i -> args.dpi_threshold <- i),
     " Only process image when always higher than this dpi");
   ("-lossless-resample",
     Arg.Float (fun i -> args.resample_factor <- i),
     " Resample lossless images to given part of original");
   ("-lossless-resample-dpi",
     Arg.Float (fun i -> args.resample_factor <- -.i),
     " Resample lossless images to given DPI");
   ("-resample-interpolate",
     Arg.Unit (fun () -> args.resample_interpolate <- true),
     " Interpolate when resampling");
   ("-squeeze",
     Arg.Unit
       (fun () ->
          args.squeeze <- true;
          args.create_objstm <- true),
     " Squeeze");
   ("-squeeze-log-to",
     Arg.String (fun s -> logto := Some s),
     " Squeeze log location");
   ("-squeeze-no-pagedata",
     Arg.Unit (fun () -> args.squeeze_pagedata <- false),
     " Don't recompress pages");
   ("-squeeze-no-recompress",
     Arg.Unit (fun () -> args.squeeze_recompress <- false),
     " Don't recompress streams");
   ("-squeeze-reprocess-pagedata-more",
     Arg.Unit (fun () -> args.squeeze_reprocess <- true),
     " Remove redundant operators from page data (slower)");
   ("-squeeze-reprocess",
     Arg.Unit (fun () -> args.squeeze_reprocess <- true),
     "");
   ("-output-json",
     Arg.Unit (setop OutputJSON),
     " Export PDF file as JSON data");
   ("-output-json-parse-content-streams",
     Arg.Unit (fun () -> args.jsonparsecontentstreams <- true),
     " Parse content streams");
   ("-output-json-no-stream-data",
     Arg.Unit (fun () -> args.jsonnostreamdata <- true),
     " Skip stream data for brevity");
   ("-output-json-decompress-streams",
     Arg.Unit (fun () -> args.jsondecompressstreams <- true),
     " Skip stream data for brevity");
   ("-output-json-clean-strings",
     Arg.Unit (fun () -> args.jsoncleanstrings <- true),
     " Convert UTF16BE strings to PDFDocEncoding when possible");
   ("-j",
     Arg.String
       (fun s ->
          args.original_filename <- s;
          args.create_objstm <- true;
          let fh = open_in_bin s in
          let pdf = Cpdfjson.of_input (Pdfio.input_of_channel fh) in
            close_in fh;
            args.inputs <- (AlreadyInMemory (pdf, s), "all", "", "", ref false, None)::args.inputs),
     " Load a PDF JSON file");
   ("-ocg-list",
     Arg.Unit (setop OCGList),
     " List optional content groups");
   ("-ocg-list-json",
     Arg.Unit (fun () -> args.format_json <- true; setop OCGList ()),
     " List optional content groups as JSON");
   ("-ocg-replace",
     Arg.String (fun s -> setop (OCGReplace s) ()),
     " Replace optional content groups from JSON");
   ("-ocg-rename",
     Arg.Unit (setop OCGRename),
     " Rename optional content group");
   ("-ocg-rename-from",
     Arg.String (fun s -> args.ocgrenamefrom <- s),
     " Rename from (with -ocg-rename)");
   ("-ocg-rename-to",
     Arg.String (fun s -> args.ocgrenameto <- s),
     " Rename to (with -ocg-rename)");
   ("-ocg-order-all",
     Arg.Unit (setop OCGOrderAll),
     " Repair /Order so all OCGs listed ");
   ("-ocg-coalesce-on-name",
     Arg.Unit (setop OCGCoalesce),
     " Coalesce OCGs with like name");
   ("-ocg-remove",
     Arg.Unit (setop OCGRemove),
     " Remove all optional content markers");
   ("-stamp-as-xobject",
     Arg.String (fun f -> setop (StampAsXObject f) ()),
     " Stamp a file as a form xobject in another");
   ("-print-font-table",
     Arg.String (fun s -> setop (PrintFontEncoding s) ()),
     " Print the /ToUnicode table for a given font, if present.");
   ("-print-font-table-page",
     Arg.Int (fun i -> args.copyfontpage <- i),
     " Set page for -print-font-table");
   ("-extract-font",
     Arg.String (fun s -> args.op <- Some (ExtractFontFile s)),
     " Extract a font");
   ("-table-of-contents",
     Arg.Unit (setop TableOfContents),
     " Typeset a table of contents from bookmarks");
   ("-toc-title",
     Arg.String (fun s -> args.toc_title <- s),
     " Set (or clear if empty) the TOC title");
   ("-toc-no-bookmark",
     Arg.Unit (fun () -> args.toc_bookmark <- false),
     " Don't add the table of contents to the bookmarks");
   ("-toc-dot-leaders",
     Arg.Unit (fun () -> args.dot_leader <- true),
     " Add a dot leader to TOC entries");
   ("-typeset",
     Arg.String (fun s -> setop (Typeset s) ()),
     " Typeset a text file as a PDF");
   ("-subformat",
     Arg.String (fun s -> args.subformat <- Some (Cpdfua.subformat_of_string s)),
     " Set subformat");
   ("-title",
     Arg.String (fun s -> args.title <- Some s),
     " Set PDF/UA title");
   ("-composition",
     Arg.Unit (setop (Composition false)),
     " Show composition of PDF");
   ("-composition-json",
     Arg.Unit (setop (Composition true)),
     " Show composition of PDF in JSON format");
   ("-text-width",
     Arg.String (fun s -> args.op <- Some (TextWidth s)),
     " Find width of a line of text");
   ("-draw",
      Arg.Unit
        (fun () ->
           args.op <- Some Draw;
           Cpdfdrawcontrol.drawing := true),
      " Begin drawing");
   ("-draw-struct-tree", Arg.Unit (fun () -> args.draw_struct_tree <- true), " Build structure trees when drawing.");
   ("-tag", Arg.String Cpdfdrawcontrol.addtag, " Begin structure item");
   ("-stag", Arg.String Cpdfdrawcontrol.addstag, " Begin structure branch");
   ("-end-tag", Arg.Unit Cpdfdrawcontrol.endtag, " End structure item");
   ("-end-stag", Arg.Unit Cpdfdrawcontrol.endstag, " End structure branch");
   ("-auto-tags", Arg.Unit (fun _ -> Cpdfdrawcontrol.autotags true), " Auto-tag paragraphs and figures");
   ("-no-auto-tags", Arg.Unit (fun _ -> Cpdfdrawcontrol.autotags false), " Don't auto-tag paragraphs and figures");
   ("-artifact", Arg.Unit (fun _ -> Cpdfdrawcontrol.artifact ()), " Begin an artifact");
   ("-end-artifact", Arg.Unit (fun _ -> Cpdfdrawcontrol.endartifact ()), " End an artifact");
   ("-no-auto-artifacts", Arg.Unit (fun _ -> Cpdfdrawcontrol.autoartifacts false), " Don't mark untagged content as artifacts");
   ("-eltinfo",
      Arg.String
        (fun s ->
           match String.split_on_char '=' s with
           | h::t ->
               let pdfobj = pdf_or_json (String.concat "" t) in
                 Cpdfdrawcontrol.eltinfo h pdfobj
           | [] -> error "addeltinfo: bad format"),
      " Add element information");
   ("-end-eltinfo", Arg.String (fun s -> Cpdfdrawcontrol.endeltinfo s), " Erase element information");
   ("-namespace",
      Arg.String
        (fun s ->
           Cpdfdrawcontrol.addnamespace
             (match s with "PDF" -> standard_namespace | "PDF2" -> pdf2_namespace | x -> x)),
      " Set the structure tree namespace");
   ("-rolemap", Arg.String (fun s -> Cpdfdrawcontrol.setrolemap s), " Set a role map");
   ("-rect", Arg.String Cpdfdrawcontrol.addrect, " Draw rectangle");
   ("-to", Arg.String Cpdfdrawcontrol.addto, " Move to");
   ("-line", Arg.String Cpdfdrawcontrol.addline, " Add line to");
   ("-bez", Arg.String Cpdfdrawcontrol.addbezier, " Add Bezier curve to path");
   ("-bez23", Arg.String Cpdfdrawcontrol.addbezier23, " Add Bezier v-op to path");
   ("-bez13", Arg.String Cpdfdrawcontrol.addbezier13, " Add Bezier y-op to path");
   ("-circle", Arg.String Cpdfdrawcontrol.addcircle, " Add circle to path");
   ("-strokecol", Arg.String Cpdfdrawcontrol.setstroke, " Set stroke colour");
   ("-fillcol", Arg.String Cpdfdrawcontrol.setfill, " Set fill colour");
   ("-stroke", Arg.Unit Cpdfdrawcontrol.stroke, " Stroke path");
   ("-fill", Arg.Unit Cpdfdrawcontrol.fill, " Fill path");
   ("-filleo", Arg.Unit Cpdfdrawcontrol.fillevenodd, " Fill path, even odd");
   ("-strokefill", Arg.Unit Cpdfdrawcontrol.strokefill, " Stroke and fill path");
   ("-strokefilleo", Arg.Unit Cpdfdrawcontrol.strokefillevenodd, " Stroke and fill path, even odd");
   ("-clip", Arg.Unit Cpdfdrawcontrol.clip, " Clip");
   ("-clipeo", Arg.Unit Cpdfdrawcontrol.clipevenodd, " Clip, even odd");
   ("-close", Arg.Unit Cpdfdrawcontrol.closepath, " Close path");
   ("-thick", Arg.String Cpdfdrawcontrol.setthickness, " Set stroke thickness");
   ("-cap", Arg.String Cpdfdrawcontrol.setcap, " Set cap");
   ("-join", Arg.String Cpdfdrawcontrol.setjoin, " Set join");
   ("-miter", Arg.String Cpdfdrawcontrol.setmiter, " Set miter limit");
   ("-dash", Arg.String Cpdfdrawcontrol.setdash, " Set dash pattern");
   ("-push", Arg.Unit Cpdfdrawcontrol.push, " Push graphics stack");
   ("-pop", Arg.Unit Cpdfdrawcontrol.pop, " Pop graphics stack");
   ("-matrix", Arg.String Cpdfdrawcontrol.setmatrix, " Append to graphics matrix");
   ("-mtrans", Arg.String Cpdfdrawcontrol.setmtranslate, " Translate the graphics matrix");
   ("-mrot", Arg.String Cpdfdrawcontrol.setmrotate, " Rotate the graphics matrix");
   ("-mscale", Arg.String Cpdfdrawcontrol.setmscale, " Scale the graphics matrix");
   ("-mshearx", Arg.String Cpdfdrawcontrol.setmshearx, " Shear the graphics matrix in X");
   ("-msheary", Arg.String Cpdfdrawcontrol.setmsheary, " Shear the graphics matrix in Y");
   ("-xobj-bbox", Arg.String Cpdfdrawcontrol.xobjbbox, " Specify the bounding box for xobjects")] @
  [("-xobj", Arg.String Cpdfdrawcontrol.startxobj, " Begin saving a sequence of graphics operators");
   ("-end-xobj", Arg.Unit Cpdfdrawcontrol.endxobj, " End saving a sequence of graphics operators");
   ("-use", Arg.String Cpdfdrawcontrol.usexobj, " Use a saved sequence of graphics operators");
   ("-draw-jpeg", Arg.String (fun s -> Cpdfdrawcontrol.addjpeg s), " Load a JPEG from file and name it");
   ("-draw-jpeg2000", Arg.String Cpdfdrawcontrol.addjpeg2000, " Load a JPEG2000 from file and name it");
   ("-draw-png", Arg.String (fun s -> Cpdfdrawcontrol.addpng s), " Load a PNG from file and name it");
   ("-image", Arg.String (fun s -> Cpdfdrawcontrol.addimage s), " Draw an image which has already been loaded");
   ("-fill-opacity", Arg.Float Cpdfdrawcontrol.addopacity, " Set opacity");
   ("-stroke-opacity", Arg.Float Cpdfdrawcontrol.addsopacity, " Set stroke opacity");
   ("-bt", Arg.Unit Cpdfdrawcontrol.addbt, " Begin text");
   ("-et", Arg.Unit Cpdfdrawcontrol.addet, " End text");
   ("-text", Arg.String Cpdfdrawcontrol.addtext, " Draw text");
   ("-stext", Arg.String Cpdfdrawcontrol.addspecialtext, " Draw text with %specials");
   ("-para", Arg.String Cpdfdrawcontrol.addpara, " Add a paragraph of text");
   ("-paras", Arg.String Cpdfdrawcontrol.addparas, " Add paragraphs of text, splitting on newlines");
   ("-indent", Arg.Float (fun f -> Cpdfdrawcontrol.indent := Some f), " Set indent for paragraphs");
   ("-leading",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             Cpdfdrawcontrol.addop (Cpdfdraw.Leading f)),
      " Set leading");
   ("-charspace",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             Cpdfdrawcontrol.addop (Cpdfdraw.CharSpace f)),
      " Set character spacing");
   ("-wordspace",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             Cpdfdrawcontrol.addop (Cpdfdraw.WordSpace f)),
      " Set word space");
   ("-textscale", Arg.Float (fun f -> Cpdfdrawcontrol.addop (Cpdfdraw.TextScale f)), " Set text scale");
   ("-rendermode", Arg.Int (fun i -> Cpdfdrawcontrol.addop (Cpdfdraw.RenderMode i)), " Set text rendering mode");
   ("-rise",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             Cpdfdrawcontrol.addop (Cpdfdraw.Rise f)),
      " Set text rise");
   ("-nl", Arg.Unit (fun () -> Cpdfdrawcontrol.addop Cpdfdraw.Newline), " New line");
   ("-newpage", Arg.Unit Cpdfdrawcontrol.addnewpage, " Move to a fresh page");
   ("-extract-stream", Arg.String (fun s -> args.op <- Some (ExtractStream s)), " Extract a stream");
   ("-extract-stream-decompress",
      Arg.String
        (fun s ->
           args.op <- Some (ExtractStream s);
           args.extract_stream_decompress <- true),
      " Extract a stream, decompressing");
   ("-replace-stream", Arg.String (fun s -> args.op <- Some (ReplaceStream s)), " Replace a stream");
   ("-replace-stream-with", Arg.String (fun s -> args.replace_stream_with <- s), " File to replace stream with");
   ("-obj", Arg.String (fun s -> args.op <- Some (PrintObj s)), " Print object");
   ("-obj-json",
      Arg.String
        (fun s ->
           args.format_json <- true;
           args.op <- Some (PrintObj s)),
      " Print object in JSON format");
   ("-replace-obj",
      Arg.String
        (fun s ->
           match String.split_on_char '=' s with
           | [a; b] -> args.op <- Some (ReplaceObj (a, b))
           | _ -> error "replace_obj: bad specification"),
      " Replace object");
   ("-remove-obj", Arg.String (fun s -> setop (RemoveObj s) ()), " Remove object");
   ("-json", Arg.Unit (fun () -> args.format_json <- true), " Format output as JSON");
   ("-verify", Arg.String (fun s -> setop (Verify s) ()), " Verify conformance to a standard");
   ("-verify-single", Arg.String (fun s -> args.verify_single <- Some s), " Verify a single test");
   ("-mark-as", Arg.String (fun s -> setop (MarkAs (Cpdfua.subformat_of_string s)) ()), " Mark as conforming to a standard");
   ("-remove-mark", Arg.String (fun s -> setop (RemoveMark (Cpdfua.subformat_of_string s)) ()), " Remove conformance mark");
   ("-print-struct-tree", Arg.Unit (fun () -> setop PrintStructTree ()), " Print structure tree");
   ("-extract-struct-tree", Arg.Unit (fun () -> setop ExtractStructTree ()), " Extract structure tree in JSON format");
   ("-replace-struct-tree", Arg.String (fun s -> setop (ReplaceStructTree s) ()), " Replace structure tree from JSON");
   ("-remove-struct-tree", Arg.Unit (fun () -> setop RemoveStructTree ()), " Remove entire structure tree");
   ("-mark-as-artifact", Arg.Unit (fun () -> setop MarkAsArtifact ()), " Mark whole file as artifact");
   ("-redact", Arg.Unit (fun () -> setop Redact ()), " Redact entire pages");
   (* A redaction preset is a comma-separated unordeded list containing at most one from each list:

      What to delete: text, all-content
      Structure removal: process-metadata
      Santization: sanitize

   These are directly translated into their equivalent command line options, and we perform them now. *)
   ("-redact-preset",
      Arg.String
        (fun s ->
           iter
             (function
              | "all-content" ->
                  args.redact_vectors <- parse_redaction_spec "remove,touches";
                  args.redact_images <- parse_redaction_spec "remove,touches";
                  args.redact_inline_images <- parse_redaction_spec "remove,touches";
                  args.redact_annotations <- parse_redaction_spec "remove,touches"
              | "all-content-scan" ->
                  args.redact_vectors <- parse_redaction_spec "remove,touches";
                  args.redact_images <- parse_redaction_spec "chop";
                  args.redact_inline_images <- parse_redaction_spec "remove,touches";
                  args.redact_annotations <- parse_redaction_spec "remove,touches"
              | "process-metadata" ->
                  args.redact_bookmarks <- parse_link_redaction_spec "remove,touches";
                  args.redact_links <- parse_link_redaction_spec "remove,touches";
                  args.redact_structure <- parse_structure_redaction_spec "remove,innermost"
              | "sanitize" ->
                  args.redact_sanitize <- true
              | x -> error ("Unknown redaction pre-set " ^ x))
             (String.split_on_char ',' s)),
      " Set redaction parameters from a pre-set.");
   ("-redact-shape", Arg.String (fun s -> setop (RedactShape s) ()), " Redact shape");
   ("-redact-apply", Arg.Unit (fun s -> setop RedactApply ()), " Apply redaction annotations");
   ("-redact-apply-appearance", Arg.Unit (fun () -> args.redact_apply_appearance <- true), " Use appearance when applying redaction annotation");
   ("-redact-apply-type", Arg.String (fun s -> setop (RedactApplyType s) ()), "Apply redaction from non-redaction annotation");
   ("-rasterize", Arg.Unit (fun () -> setop Rasterize ()), " Rasterize pages");
   ("-rasterize-remake", Arg.Unit (fun () -> args.rast_remake <- true), " Remake PDF when rasterizing");
   ("-rasterize-alpha", Arg.Unit (fun () -> args.rast_device <- "png16malpha"), " Rasterize in RGBA");
   ("-rasterize-gray", Arg.Unit (fun () -> args.rast_device <- "pnggray"), " Rasterize in grayscale");
   ("-rasterize-1bpp", Arg.Unit (fun () -> args.rast_device <- "pngmono"), " Rasterize in monochrome");
   ("-rasterize-jpeg", Arg.Unit (fun () -> args.rast_device <- "jpeg"), " Rasterize as JPEG");
   ("-rasterize-jpeg-gray", Arg.Unit (fun () -> args.rast_device <- "jpeggray"), " Rasterize as JPEG in grayscale");
   ("-rasterize-res", Arg.Float (fun f -> args.rast_res <- f), " Rastierization resolution");
   ("-rasterize-annots", Arg.Unit (fun () -> args.rast_annots <- true), " Rasterize annotations");
   ("-rasterize-no-antialias", Arg.Unit (fun () -> args.rast_antialias <- false), " Don't antialias when rasterizing");
   ("-rasterize-downsample", Arg.Unit (fun () -> args.rast_downsample <- true), " Antialias by downsampling");
   ("-rasterize-jpeg-quality", Arg.Int (fun i -> args.rast_jpeg_quality <- i), " Set JPEG quality");
   ("-output-image", Arg.Unit (fun () -> args.op <- Some OutputImage), " Output pages as images");
   ("-in", Arg.Unit (fun () -> args.output_unit <- Pdfunits.Inch), " Output dimensions in inches");
   ("-cm", Arg.Unit (fun () -> args.output_unit <- Pdfunits.Centimetre), " Output dimensions in centimetres");
   ("-mm", Arg.Unit (fun () -> args.output_unit <- Pdfunits.Millimetre), " Output dimensions in millimetres");
   ("-remove-javascript", Arg.Unit (fun () -> setop RemoveJavaScript ()), " Remove JavaScript");
   ("-contains-javascript", Arg.Unit (fun () -> setop ContainsJavaScript ()), " Detect if a PDF contains JavaScript");
   ("-check-transparency", Arg.Unit (fun () -> setop CheckTransparency ()), " List pages which contain transparency");
   ("-portfolio", Arg.Unit (fun () -> setop Portfolio ()), " Build a PDF portfolio");
   ("-pf", Arg.String (fun s -> args.portfolio_files <- {filename = s; relationship = None; description = None}::args.portfolio_files), " Add a portfolio file");
   ("-pfd", Arg.String (fun s -> match args.portfolio_files with h::t -> args.portfolio_files <- {h with description = Some s}::t | [] -> error "no portfolio file to take description. Portfolio file goes first."), " Set portfolio file description");
   ("-pfr", Arg.String (fun s -> match args.portfolio_files with h::t -> args.portfolio_files <- {h with relationship = Some s}::t | [] -> error "no portfolio file to take relationship"), " Set portfolio file relationship. Portfolio file goes first.");
   ("-remove-article-threads", Arg.Unit (fun () -> setop RemoveArticleThreads ()), " Remove article threads");
   ("-remove-page-piece", Arg.Unit (fun () -> setop RemovePagePiece ()), " Remove page piece dictionaries");
   ("-remove-search-index", Arg.Unit (fun () -> setop RemoveSearchIndex ()), " Remove search index");
   ("-remove-output-intents", Arg.Unit (fun () -> setop RemoveOutputIntents ()), " Remove output intents");
   ("-remove-web-capture", Arg.Unit (fun () -> setop RemoveWebCapture ()), " Remove web capture data");
   ("-remove-procsets", Arg.Unit (fun () -> setop RemoveProcsets ()), " Remove procsets");
   ("-sig-info", Arg.Unit (fun () -> setop SigInfo ()), " Show digital signature information");
   ("-update", Arg.Unit (fun () -> args.update <- true), " Update file by appending");
   ("-debug",
      Arg.Unit
        (fun () ->
           set Pdfread.read_debug;
           set Pdfwrite.write_debug;
           set Pdfcrypt.crypt_debug;
           set Pdfops.debug;
           args.debug <- true),
      " Show debug information");
   ("-debug-crypt", Arg.Unit (fun () -> args.debugcrypt <- true), " Show encryption debug information");
   ("-debug-malformed", Arg.Set Pdfread.debug_always_treat_malformed, " Always treat files as malformed");
   ("-debug-stderr-to-stdout", Arg.Unit (fun () -> Pdfe.logger := (fun s -> print_string s; flush stdout)), " Log to stdout instead of stderr");
   ("-debug-readable-ops",
      Arg.Unit
        (fun () ->
           Pdfops.whitespace := "\n";
           Pdfops.always_add_whitespace := true;
           Pdfops.write_comments := true),
      " Use newlines as whitespace in page content streams");
   ("-stay-on-error", Arg.Unit (fun () -> set stay_on_error), " Do not call exit() after an error");
   ("-remove-stream-content", Arg.Unit (fun () -> setop RemoveStreamContent ()), " Remove stream content for debugging");
   ("-text-90", Arg.Unit (fun () -> args.text_rotation <- Cpdfaddtext.Rot90), " Rotate text to 90 degrees");
   ("-text-180", Arg.Unit (fun () -> args.text_rotation <- Cpdfaddtext.Rot180), " Rotate text to 180 degrees");
   ("-text-270", Arg.Unit (fun () -> args.text_rotation <- Cpdfaddtext.Rot270), " Rotate text to 270 degrees");
   ("-url-border", Arg.Unit (fun () -> args.url_border <- true), " Add a border to URLs");
   ("-show-bboxes", Arg.Unit (fun () -> setop (ShowBoundingBoxes "") ()), " Show bounding boxes");
   ("-show-bboxes-shape", Arg.String (fun s -> setop (ShowBoundingBoxes s) ()), " Show bounding boxes in a given shape");
   ("-light", Arg.Unit (fun () -> args.show_bboxes_light <- true), " Use light colours for bounding boxes");
   ("-reveal-text", Arg.Unit (fun () -> setop RevealText ()), " Reveal hidden text");
   ("-page-content", Arg.Unit (fun () -> setop PageContentJSON ()), " Export page content as JSON");
   ("-pc-no-images", Arg.Unit (fun () -> args.page_content_images <- false), " Don't list images in page content");
   ("-pc-no-text", Arg.Unit (fun () -> args.page_content_text <- false), " Don't list text in page content");
   ("-pc-no-graphics", Arg.Unit (fun () -> args.page_content_graphics <- false), " Don't list paths and shadings in page content");
   ("-annotate", Arg.String (fun s -> setop AddAnnotation (); args.rectangle <- s), " Annotate pages");
   ("-annot-type", Arg.String (fun s -> args.annotation_subtypes <- annotation_subtypes_of_string s), " Select annotation type")] @
  [("-annot-no-type", Arg.String (fun s -> args.annotation_no_subtypes <- annotation_subtypes_of_string s), " Select annotation types to avoid");
   ("-redact-text", Arg.String (fun s -> args.redact_text <- parse_redaction_spec s), " Specify annotation redaction mode");
   ("-redact-images", Arg.String (fun s -> args.redact_images <- parse_redaction_spec s), " Specify annotation redaction mode");
   ("-redact-inline-images", Arg.String (fun s -> args.redact_inline_images <- parse_redaction_spec s), " Specify annotation redaction mode");
   ("-redact-vectors", Arg.String (fun s -> args.redact_vectors <- parse_redaction_spec s), " Specify annotation redaction mode");
   ("-redact-annotations", Arg.String (fun s -> args.redact_annotations <- parse_redaction_spec s), " Specify annotation redaction mode");
   ("-redact-bookmarks", Arg.String (fun s -> args.redact_bookmarks <- parse_link_redaction_spec s), " Specify bookmark redaction mode");
   ("-redact-links", Arg.String (fun s -> args.redact_links <- parse_link_redaction_spec s), " Specify link redaction mode");
   ("-redact-structure", Arg.String (fun s -> args.redact_structure <- parse_structure_redaction_spec s), " Redact structure tree information");
   ("-redact-invert", Arg.Unit (fun () -> args.redact_invert <- true), " Invert redaction area");
   ("-redact-no-show", Arg.Unit (fun () -> args.redact_show <- false), " Do not show redaction area");
   ("-remove-marked-content", Arg.Unit (fun () -> setop RemoveMarkedContent ()), " Remove marked content operators");
   ("-remove-acroform", Arg.Unit (fun () -> setop RemoveAcroForm ()), " Remove AcroForm");
   ("-redact-overlay", Arg.String (fun s -> args.redact_overlay_text <- Some s), " Supply overlay text for redaction annotation");
   ("-redact-repeat", Arg.Unit (fun () -> args.redact_overlay_repeat <- true), " Repeat overlay text");
   ("-redact-auto-size", Arg.Unit (fun () -> args.redact_overlay_auto_size <- true), " Auto size overlay text");
   ("-flatten-annotations", Arg.Unit (fun () -> setop FlattenAnnotations ()), " Flatten Annotations");
   ("-redact-opacity", Arg.Float (fun f -> args.redaction_annotation_applied_opacity <- f), " Set redaction annotation applied opacity");
   ("-margin",
      Arg.String
        (fun s ->
           let f = Cpdfcoord.parse_single_number (Pdf.empty ()) s in
             args.margin <- Some f),
      " Set page magin");
   ("-sanitize", Arg.Unit (setop Sanitize), " Sanitize document");
   ("-remove-page-comments", Arg.Unit (setop RemovePageComments), " Remove page comments");
   ("-only-invisible", Arg.Unit (fun () -> args.only_invisible <- true), " Only remove invisible text");
   ("-redact-sanitize", Arg.Unit (fun () -> args.redact_sanitize <- true), " Sanitize after redaction");
   ("-remove-thumbnails", Arg.Unit (fun () -> setop RemoveThumbnails ()), " Remove thumbnails");
   (* Undocumented. *)
   ("-test-extract-text", Arg.Unit (fun () -> setop TestExtractText ()), "")]

let specs = sort compare specs

let empty_specs =
  ("-help", Arg.Unit (fun () -> ()), "")::
  ("--help", Arg.Unit (fun () -> ()), "")::
  map (fun (a, b, c) -> (a, b, "")) specs

let usage_msg =
"Syntax: cpdf [<operation>] [<input files>] [-o <output file>]\n\n\
Copyright Coherent Graphics Ltd. Version " ^ (if agpl then "AGPLv3-licensed " else "") ^ string_of_int major_version ^ "." ^ string_of_int minor_version ^ (if minor_minor_version > 0 then "." ^ string_of_int minor_minor_version else "") ^ " " ^ version_date ^ "\n\n\
https://www.coherentpdf.com/\n\n\
Full manual: https://www.coherentpdf.com/cpdfmanual.pdf\n\n\
For man page, where available, type 'man cpdf' at command line.\n\
Or online at https://www.coherentpdf.com/cpdf.1.html\n\n\
For summary of command line arguments type 'cpdf -summary'."

(* Reading and writing *)
let filesize name =
  try
   let x = open_in_bin name in
     let r = in_channel_length x in
       close_in x;
       r
  with
    _ -> 0

(* Mend PDF file with Ghostscript. We use this if a file is malformed and CPDF
 * cannot mend it. It is copied to a temporary file, fixed, then we return None or Some (pdf). *)
let mend_pdf_file_with_ghostscript filename =
  Cpdfutil.check_injectible filename;
  match args.path_to_ghostscript with
  | "" ->
      Pdfe.log "Please supply path to gs with -gs\n";
      exit 2
  | _ ->
      Pdfe.log "CPDF could not mend. Attempting to mend file with gs\n";
      let tmpout = Filename.temp_file "cpdf" ".pdf" in
        tempfiles := tmpout::!tempfiles;
        let gscall =
          Filename.quote_command args.path_to_ghostscript
            ((if args.gs_quiet then ["-dQUIET"] else []) @
            ["-dNOPAUSE"; "-sDEVICE=pdfwrite"; "-sOUTPUTFILE=" ^ tmpout; "-dBATCH"; filename])
        in
          match Sys.command gscall with
          | 0 -> Pdfe.log "Succeeded!\n"; tmpout
          | _ -> Pdfe.log "Could not fix malformed PDF file, even with gs\n"; exit 2

exception StdInBytes of bytes

(* The string raised by Pdfread when the requested revision is not in the file. *)
let bad_revision_string = "Requested revision does not exist."

let bad_revision ?revision name =
  Cpdferror.error
    (match revision with
     | Some r when r > 0 -> Printf.sprintf "Requested revision %i does not exist in %s" r name
     | _ -> Printf.sprintf "Requested revision does not exist in %s" name)

let pdf_of_stdin ?revision user_pw owner_pw =
  let rbytes = ref (mkbytes 0) in
  try 
    let user_pw = Some user_pw
    and owner_pw = if owner_pw = "" then None else Some owner_pw in
      let o, bytes = Pdfio.input_output_of_bytes 16384 in
        try
          while true do o.Pdfio.output_char (input_char stdin) done;
          Pdf.empty ()
        with
          End_of_file ->
            let thebytes = Pdfio.extract_bytes_from_input_output o bytes in
            rbytes := thebytes;
            let user_pw, owner_pw =
              Cpdfsaslprep.prepare_for_read
                (fun () -> Cpdfsaslprep.input_is_aes256 ?revision (Pdfio.input_of_bytes thebytes))
                user_pw owner_pw
            in
            let i = Pdfio.input_of_bytes thebytes in
              pdfread_pdf_of_input ?revision user_pw owner_pw i
   with
   | Pdf.PDFError s when s = bad_revision_string -> bad_revision ?revision "standard input"
   | Cpdferror.SoftError _ as e -> raise e (* Bad password, or malformed earlier revision *)
   | _ -> raise (StdInBytes !rbytes)

let rec get_single_pdf ?(revisions=false) ?(decrypt=true) ?(fail=false) ?(reread=false) op read_lazy =
  let failout () =
    if fail then begin
      (* Reconstructed with ghostscript, but then we couldn't read it even then. Do not loop. *)
      Pdfe.log "Failed to read gs-reconstructed PDF even though gs succeeded\n";
      exit 2
    end
  in
  let warn_gs () =
    begin match args.inputs with
      (InFile inname, _, _, _, _, _)::_ ->
        begin try ignore (close_in (open_in_bin inname)) with _ ->
          Pdfe.log (Printf.sprintf "File %s does not exist\n" inname);
          exit 2
        end
    | _ -> ()
    end;
    Pdfe.log "get_single_pdf: failed to read malformed PDF file. Consider using -gs-malformed\n";
    exit 2
  in
  match args.inputs with
  | (InFile inname, x, u, o, y, revision) as input::more ->
      let revision = if revisions then Some ~-1 else revision in
      input_filenames := inname :: !input_filenames;
      Cpdfutil.progress_line (Printf.sprintf "<<< Reading %s" inname);
      if args.squeeze && not reread then
        Printf.printf "Initial file size is %i bytes\n" (filesize inname);
      let pdf =
        try 
          if read_lazy then
            pdfread_pdf_of_channel_lazy ?revision (optstring u) (optstring o) (open_in_bin inname)
          else
            pdfread_pdf_of_file ?revision (optstring u) (optstring o) inname
        with
        | Cpdferror.SoftError _ as e -> raise e (* Bad password, or malformed earlier revision *)
        | Pdfread.Revisions n -> raise (Pdfread.Revisions n)
        | Pdf.PDFError s when s = bad_revision_string -> bad_revision ?revision inname
        | _ ->
            if args.gs_malformed then
              begin
                failout ();
                let newname = mend_pdf_file_with_ghostscript inname in
                  args.inputs <- (InFile newname, x, u, o, y, revision)::more;
                  get_single_pdf ~revisions ~decrypt ~fail:true op read_lazy
              end
            else
              warn_gs ()
      in
        args.was_encrypted <- Pdfcrypt.is_encrypted pdf;
        if decrypt then decrypt_if_necessary input op pdf else pdf
  | (StdIn, x, u, o, y, revision) as input::more ->
      Cpdfutil.progress_line (Printf.sprintf "<<< Reading file from stdin");
      let revision = if revisions then Some ~-1 else revision in
      let pdf =
        try pdf_of_stdin ?revision u o with
          StdInBytes b ->
            if args.gs_malformed then
              begin
                failout ();
                let inname = Filename.temp_file "cpdf" ".pdf" in
                tempfiles := inname::!tempfiles;
                let fh = open_out_bin inname in
                Pdfio.bytes_to_output_channel fh b;
                close_out fh;
                let newname = mend_pdf_file_with_ghostscript inname in
                args.inputs <- (InFile newname, x, u, o, y, revision)::more;
                get_single_pdf ~revisions ~decrypt ~fail:true op read_lazy
              end
            else
              warn_gs ()
      in
        args.was_encrypted <- Pdfcrypt.is_encrypted pdf;
        if decrypt then decrypt_if_necessary input op pdf else pdf
  | (AlreadyInMemory (pdf, s), _, _, _, _, _)::_ ->
      (* For now, any file we have read or created will have 1 revision, because we don't preserve them. *)
      if revisions then raise (Pdfread.Revisions 1) else pdf
  | _ ->
      raise (Arg.Bad "cpdf: No input specified.\n")

let filenames = null_hash ()

let squeeze_logto filename x =
  let fh = open_out_gen [Open_wronly; Open_creat] 0o666 filename in
    seek_out fh (out_channel_length fh);
    output_string fh x;
    close_out fh

(* This now memoizes on the name of the file to make sure we only load each
file once *)
let rec get_pdf_from_input_kind ?(read_lazy=false) ?(decrypt=true) ?(fail=false) ((_, x, u, o, y, revision) as input) op ik =
  let failout () =
    if fail then begin
      (* Reconstructed with ghostscript, but then we couldn't read it even then. Do not loop. *)
      Pdfe.log "Failed to read gs-reconstructed PDF even though gs succeeded\n";
      exit 2
    end
  in
  let warn_gs () =
    begin match input with
      (InFile inname, _, _, _, _, _) ->
        begin try ignore (close_in (open_in_bin inname)) with _ ->
          Pdfe.log (Printf.sprintf "File %s does not exist\n" inname);
          exit 2
        end
    | _ -> ()
    end;
    Pdfe.log "get_pdf_from_input_kind: failed to read malformed PDF file. Consider using -gs-malformed\n";
    exit 2
  in
  match ik with
  | AlreadyInMemory (pdf, _) -> pdf
  | InFile s ->
      input_filenames := s :: !input_filenames;
      Cpdfutil.progress_line (Printf.sprintf "<<< Reading %s" s);
      if args.squeeze then
        begin
          let size = filesize s in
            initial_file_size := size;
            let str = Printf.sprintf "Initial file size is %i bytes\n" size in
            begin match !logto with
            | None -> print_string str
            | Some filename -> squeeze_logto filename str
            end
        end;
      begin try Hashtbl.find filenames s with
        Not_found ->
          let pdf =
            try
              if read_lazy then
                pdfread_pdf_of_channel_lazy ?revision (optstring u) (optstring o) (open_in_bin s)
              else
                pdfread_pdf_of_file ?revision (optstring u) (optstring o) s
            with
            | Cpdferror.SoftError _ as e -> raise e (* Bad password, or malformed earlier revision *)
            | Pdf.PDFError e when e = bad_revision_string -> bad_revision ?revision s
            | e ->
                Printf.printf "%s\n" (Printexc.to_string e);
                if args.gs_malformed then
                  begin
                    failout ();
                    let newname = mend_pdf_file_with_ghostscript s in
                      get_pdf_from_input_kind ~fail:true (InFile newname, x, u, o, y, revision) op (InFile newname);
                  end
                else
                  warn_gs ()
          in
            args.was_encrypted <- Pdfcrypt.is_encrypted pdf;
            let pdf = if decrypt then decrypt_if_necessary input op pdf else pdf in
              Hashtbl.add filenames s pdf; pdf
      end
  | StdIn ->
      Cpdfutil.progress_line (Printf.sprintf "<<< Reading file from stdin");
      let pdf =
        try pdf_of_stdin ?revision u o with
          StdInBytes b ->
            if args.gs_malformed then
              begin
                failout ();
                let inname = Filename.temp_file "cpdf" ".pdf" in
                tempfiles := inname::!tempfiles;
                let fh = open_out_bin inname in
                Pdfio.bytes_to_output_channel fh b;
                close_out fh;
                let newname = mend_pdf_file_with_ghostscript inname in
                get_pdf_from_input_kind ~fail:true (InFile newname, x, u, o, y, revision) op (InFile newname);
              end
            else
              warn_gs ()
      in
        args.was_encrypted <- Pdfcrypt.is_encrypted pdf;
        if decrypt then decrypt_if_necessary input op pdf else pdf

let set_producer s pdf =
  ignore (Cpdfmetadata.set_pdf_info ("/Producer", Pdf.String (Pdftext.pdfdocstring_of_utf8 s), 0) pdf)

let set_creator s pdf =
  ignore (Cpdfmetadata.set_pdf_info ("/Creator", Pdf.String (Pdftext.pdfdocstring_of_utf8 s), 0) pdf)

(* Are two filenames the same file? If the files can be found, we compare device
and inode, so that differently-written names for the same file are caught. *)
let same_file a b =
  a = b ||
    try
      let sa = Unix.stat a and sb = Unix.stat b in
        sa.Unix.st_dev = sb.Unix.st_dev && sa.Unix.st_ino = sb.Unix.st_ino
    with _ -> false

(* Is the output filename the same file as one of the files we read input from? *)
let output_clashes_with_input outname =
  let innames =
    !input_filenames
    @ option_map (function (InFile s, _, _, _, _, _) -> Some s | _ -> None) args.inputs
  in
    List.exists (same_file outname) innames

(* Copy the file [src] to the file [dst], truncating [dst] first. *)
let copy_file src dst =
  let ic = open_in_bin src in
    begin try
      let oc = open_out_bin dst in
        begin try
          let buf = Bytes.create 65536 in
          let rec copy () =
            let n = input ic buf 0 65536 in
              if n > 0 then (output oc buf 0 n; copy ())
          in
            copy ();
            close_out oc
        with e -> close_out_noerr oc; raise e end
    with e -> close_in_noerr ic; raise e end;
    close_in ic

(* Write output to a file with [write], which takes a filename. If the output
file is also an input file, we must not overwrite it while writing, since the
input may still be being read from (lazily). Even if not, a failure part way
through would destroy the input. So we write to a temporary file in the same
directory, and copy it over the output file only once it is complete. We copy
rather than rename so that the output file keeps its permissions and links, and
because on Windows a file which is open (here, for reading) cannot be replaced
by renaming, but can be overwritten.

Incremental updates (-update) append to the file they are given. When the
output is the input file, we write directly. Otherwise, the temporary file
starts as a copy of the input file, so that the output is the input with the
update appended, rather than the update appended to whatever the output file
held before. *)
let write_output_file outname write =
  let clashes = output_clashes_with_input outname in
  if args.update && clashes || not args.update && not clashes then write outname else
    let input_to_update =
      if not args.update then None else
        match
          option_map (function (InFile s, _, _, _, _, _) -> Some s | _ -> None) args.inputs
        with
        | s::_ -> Some s
        | [] -> error "-update requires the input to be a file"
    in
    let temp =
      Filename.temp_file ~temp_dir:(Filename.dirname outname) "cpdf" ".tmp"
    in
      (* Register it, so that it is removed if we exit early *)
      tempfiles := temp :: !tempfiles;
      begin try
        begin match input_to_update with Some s -> copy_file s temp | None -> () end;
        write temp
      with e -> (try Sys.remove temp with _ -> ()); raise e end;
      begin try copy_file temp outname with e ->
        (* Keep the temporary file, since the output file may be damaged. *)
        tempfiles := List.filter (( <> ) temp) !tempfiles;
        Pdfe.log
          (Printf.sprintf
             "Failed to copy output to %s (%s). The complete output is in %s\n"
             outname (Printexc.to_string e) temp);
        raise e
      end;
      tempfiles := List.filter (( <> ) temp) !tempfiles;
      try Sys.remove temp with _ -> ()

(* The same, but for writing to an output channel. *)
let write_output_channel ?(binary = true) outname write =
  write_output_file outname
    (fun filename ->
       let ch = if binary then open_out_bin filename else open_out filename in
         try write ch; close_out ch with e -> close_out_noerr ch; raise e)

(* The input whose passwords -recrypt uses, if not the first. Set when merging,
to the one encrypted input. *)
let recrypt_input = ref None

let really_write_pdf ?(encryption = None) ?(is_decompress=false) mk_id pdf outname =
  if args.producer <> None then set_producer (unopt args.producer) pdf;
  if args.creator <> None then set_creator (unopt args.creator) pdf;
  if args.debugcrypt then Printf.printf "really_write_pdf\n";
  (* Incremental updates are never linearized: -l is ignored with -update. *)
  let will_linearize =
    not args.update
    && (args.linearize || args.keeplinearize && pdf.Pdf.was_linearized)
  in
  (* Write a linearized file, returning true. If linearization fails, return
  false, so that the file is written without linearization instead. *)
  let linearization_failed = ref false in
  let linearize ?recrypt outname =
    (* Object streams are used in the same circumstances as for ordinary
    output: if asked for, or if the input had them and they are preserved. *)
    let object_streams =
      args.create_objstm
      || args.preserve_objstm
         && Hashtbl.length pdf.Pdf.objects.Pdf.object_stream_ids > 0
    in
    (* As for ordinary output, recryption takes precedence over -encrypt. *)
    let encrypt = if recrypt = None then encryption else None in
    will_linearize &&
      try
        Pdflinearize.pdf_to_file
          ~mk_id:false ~object_streams
          ~compress_objstm:(not is_decompress || args.decompress_just_content)
          ?encrypt ?recrypt pdf outname;
        true
      with
        Pdf.PDFError e ->
          Pdfe.log (Printf.sprintf "Linearization failed: %s\n" e);
          linearization_failed := true;
          false
  in
    if args.debugcrypt then
      Printf.printf "args.recrypt = %b, args.was_encrypted = %b\n"
        args.recrypt args.was_encrypted;
    (* Generate the /ID from the real output name, since we may write to a
    temporary file first. *)
    if mk_id then Pdf.change_id pdf outname;
    let mk_id = false in
    write_output_file outname (fun outname ->
      if args.recrypt && args.was_encrypted then
        begin
          if args.debugcrypt then
            Printf.printf "Recrypting in really_write_pdf\n";
          match
            match !recrypt_input with
            | Some input -> [input]
            | None -> args.inputs
          with
            [] -> raise (Pdf.PDFError "no input in recryption")
          | (_, _, user_pw, owner_pw, _, _)::_ ->
              let best_password =
                Cpdfsaslprep.prepare_for_pdf pdf (if owner_pw <> "" then owner_pw else user_pw)
              in
                if not (linearize ~recrypt:best_password outname) then
                  Pdfwrite.pdf_to_file_options
                    ~update:args.update
                    ~preserve_objstm:args.preserve_objstm
                    ~generate_objstm:args.create_objstm
                    ~compress_objstm:(not is_decompress || args.decompress_just_content)
                    ~recrypt:(Some best_password)
                    None mk_id pdf outname
        end
      else
        begin
          if args.debugforce || not args.was_encrypted || args.was_decrypted_with_owner then
            begin
              if args.debugcrypt then
                Printf.printf "Pdf to file in really_write_pdf\n";
              if not (linearize outname) then
                Pdfwrite.pdf_to_file_options
                  ~update:args.update
                  ~preserve_objstm:args.preserve_objstm
                  ~generate_objstm:args.create_objstm
                  ~compress_objstm:(not is_decompress || args.decompress_just_content)
                  encryption mk_id pdf outname
            end
          else
            soft_error
              "You must supply -recrypt here (to make output encrypted), or add -decrypt-force (to decrypt anyway), or provide the owner password (to decrypt)."
        end);
    if !linearization_failed then
      soft_error "File written without linearization.";
    if args.squeeze then
      let s = filesize outname in
        begin
          let str =
            if !initial_file_size = 0 then
              Printf.sprintf "Final file size is %i bytes.\n" s
            else
              Printf.sprintf
                "Final file size is %i bytes, %.2f%% of original.\n"
                s
                ((float s /. float !initial_file_size) *. 100.)
          in
          match !logto with
          | None -> print_string str
          | Some filename -> squeeze_logto filename str
        end

let write_pdf ?(encryption = None) ?(is_decompress=false) mk_id pdf =
  if args.debugcrypt then Printf.printf "write_pdf\n";
  if args.create_objstm && not (args.keepversion || pdf.Pdf.major > 1)
    then pdf.Pdf.minor <- max pdf.Pdf.minor 5;
    match args.out with
    | NoOutputSpecified ->
        output_pdfs =| pdf
    | File outname ->
        Cpdfutil.progress_line (Printf.sprintf ">>> Writing %s" outname);
        begin match encryption with
          None ->
            (* Remove unreferenced objects first, so that we don't recompress
            streams which are not to be written. Not for an incremental update:
            an object unreferenced in memory may still be referenced by
            unchanged objects in the file (for example an indirect /Length,
            which is made direct when read), and the update would free it. *)
            if not args.update then Pdf.remove_unreferenced pdf;
            if not is_decompress && not args.update then
              begin
                ignore (Cpdfsqueeze.recompress_pdf pdf);
                if args.squeeze then
                  begin
                    Cpdfsqueeze.squeeze ~pagedata:args.squeeze_pagedata ~reprocess:args.squeeze_reprocess ?logto:!logto pdf;
                    (* Squeezing may leave objects unreferenced. *)
                    Pdf.remove_unreferenced pdf
                  end
              end;
            really_write_pdf ~is_decompress mk_id pdf outname
        | Some _ ->
            really_write_pdf ~encryption ~is_decompress mk_id pdf outname
        end
    | Stdout ->
        Cpdfutil.progress_line (Printf.sprintf ">>> Writing to stdout");
        let temp = Filename.temp_file "cpdfstdout" ".pdf" in
          begin match encryption with
            None -> 
              (* As above. *)
              if not args.update then Pdf.remove_unreferenced pdf;
              if not is_decompress && not args.update then
                begin
                  ignore (Cpdfsqueeze.recompress_pdf pdf);
                  if args.squeeze then
                    begin
                      Cpdfsqueeze.squeeze ~pagedata:args.squeeze_pagedata ~reprocess:args.squeeze_reprocess ?logto:!logto pdf;
                      (* Squeezing may leave objects unreferenced. *)
                      Pdf.remove_unreferenced pdf
                    end
                end;
                really_write_pdf ~encryption ~is_decompress mk_id pdf temp;
          | Some _ ->
              really_write_pdf ~encryption ~is_decompress mk_id pdf temp
          end;
          let temp_file = open_in_bin temp in
            try
              while true do output_char stdout (input_char temp_file) done;
              assert false
            with
              End_of_file ->
                begin try close_in temp_file; Sys.remove temp with
                  e -> Pdfe.log (Printf.sprintf "Failed to remove temp file %s (%s)\n" temp (Printexc.to_string e))
                end;
                flush stdout (*r For Windows *)

(* Find the stem of a filename *)
let stem s =
  implode
    (rev (tail_no_fail
      (dropwhile
        (neq '.') (rev (explode (Filename.basename s))))))

(* When splitting without -process-struct-trees, drop the structure tree from
the input. *)
let drop_struct_tree_for_split pdf =
  if not args.process_struct_trees then
    match Pdf.lookup_obj pdf pdf.Pdf.root with
    | Pdf.Dictionary d when List.mem_assoc "/StructTreeRoot" d ->
        let d = Pdf.remove_dict_entry (Pdf.remove_dict_entry (Pdf.Dictionary d) "/StructTreeRoot") "/MarkInfo" in
          Pdf.addobj_given_num pdf (pdf.Pdf.root, d);
          Pdf.remove_unreferenced pdf
    | _ -> ()

let fast_write_split_pdfs
  ?(names=[]) enc splitlevel original_filename sq spec main_pdf pagenums pdf_pages
=
  let marks = Pdfmarks.read_bookmarks ~preserve_actions:true main_pdf in
  let pdf_of_pages =
    Pdfpage.pdf_of_pages_prepare
      ~retain_numbering:args.retain_numbering
      ~process_struct_tree:args.process_struct_trees main_pdf
  in
    iter2
      (fun number pagenums ->
         let pdf = pdf_of_pages pagenums in
           let startpage, endpage = extremes pagenums in
             let name =
               if names <> [] then List.nth names (number - 1) else
                 Cpdfbookmarks.name_of_spec
                   marks main_pdf splitlevel spec number
                   (stem original_filename) startpage endpage
             in
               (* pdf_of_pages returns only the objects reachable from the new
               document, so there is nothing unreferenced to remove. *)
               if sq then Cpdfsqueeze.squeeze ~pagedata:args.squeeze_pagedata ~reprocess:args.squeeze_reprocess ?logto:!logto pdf;
               Cpdfutil.progress_line (Printf.sprintf ">>> Writing %s" name);
               really_write_pdf ~encryption:enc (not (enc = None)) pdf name)
      (indx pagenums)
      pagenums

(* Return list, in order, a *set* of page numbers of bookmarks at a given level *)
let bookmark_pages level pdf =
  let refnums = Pdf.page_reference_numbers pdf in
  let fastrefnums = hashtable_of_dictionary (combine refnums (indx refnums)) in
    setify_preserving_order
      (option_map
        (function
           l when l.Pdfmarks.level = level ->
             Some (Pdfpage.pagenumber_of_target ~fastrefnums pdf l.Pdfmarks.target)
         | _ -> None)
        (Pdfmarks.read_bookmarks ~preserve_actions:false pdf))

let split_at_bookmarks
  enc original_filename ~squeeze level spec pdf
=
  let pdf_pages = Pdfpage.pages_of_pagetree pdf in
    let points = bookmark_pages level pdf in
      let endpage = length pdf_pages in
      let points =
        lose (fun x -> x <= 0 || x > endpage) (map pred points)
      in
        let pts = splitat points (indx pdf_pages) in
          fast_write_split_pdfs
            enc level original_filename squeeze spec pdf pts pdf_pages

let split_pdf
  enc original_filename
  chunksize ~squeeze
  spec pdf
=
  let pdf_pages = Pdfpage.pages_of_pagetree pdf in
    fast_write_split_pdfs
      enc 0 original_filename squeeze spec pdf
      (splitinto chunksize (indx pdf_pages)) pdf_pages

(* Given a PDF, write the split as if we had selected pages, and return its filesize. Delete it. *)
let split_max_fits pdf_of_pages s p q =
  if q < p then error "split_max_fits" else
  let filename = Filename.temp_file "cpdf" "sm" in
  let range = ilist p q in
  let newpdf = pdf_of_pages range in
    let r = args.out in
      args.out <- File filename;
      write_pdf false newpdf;
      args.out <- r;
      let fh = open_in_bin filename in
      let size = in_channel_length fh in
        begin try close_in fh; Sys.remove filename with _ -> () end;
        size <= s

(* Binary search on q from current value down to p to find max which fits. Returns q. Upon failure, returns -1 *)
let rec split_max_search pdf_of_pages s b p q =
  if p = q then
    if split_max_fits pdf_of_pages s b q then q else -1
  else
    let half = (q + p) / 2 in
      if split_max_fits pdf_of_pages s b (half + 1)
        then split_max_search pdf_of_pages s b (half + 1) q
        else split_max_search pdf_of_pages s b p half

let split_max enc original_filename ~squeeze output_spec s pdf =
  let outs = ref [] in
  let p = ref 1 in
  let endpage = Pdfpage.endpage pdf in
  let q = ref endpage in
  let pdf_of_pages =
    Pdfpage.pdf_of_pages_prepare
      ~process_struct_tree:args.process_struct_trees
      ~retain_numbering:args.retain_numbering pdf
  in
    while !p < !q || !p = endpage do
      let newq = split_max_search pdf_of_pages s !p !p !q in
        if newq = -1 then (Printf.eprintf "Failed to make small enough split at page %i. No files written.\n" !p; exit 2) else
          begin
            (*Printf.printf "Pages %i-%i will fit...\n%!" !p newq;*)
            outs := ilist !p newq::!outs;
            p := newq + 1;
            q := endpage
          end
    done;
    fast_write_split_pdfs enc 0 original_filename squeeze output_spec pdf (rev !outs) (Pdfpage.pages_of_pagetree pdf)

let getencryption pdf =
  match Pdfread.what_encryption pdf with
  | None | Some Pdfwrite.AlreadyEncrypted -> "Not encrypted"
  | Some Pdfwrite.PDF40bit -> "40bit"
  | Some Pdfwrite.PDF128bit -> "128bit"
  | Some (Pdfwrite.AES128bit true) -> "128bit AES, Metadata encrypted"
  | Some (Pdfwrite.AES128bit false) -> "128bit AES, Metadata not encrypted"
  | Some (Pdfwrite.AES256bit true) -> "256bit AES, Metadata encrypted"
  | Some (Pdfwrite.AES256bit false) -> "256bit AES, Metadata not encrypted"
  | Some (Pdfwrite.AES256bitISO true) -> "256bit AES ISO, Metadata encrypted"
  | Some (Pdfwrite.AES256bitISO false) -> "256bit AES ISO, Metadata not encrypted"

let write_json output pdf =
  match output with
  | NoOutputSpecified ->
      error "-output-json: no output name specified"
  | Stdout ->
      Cpdfjson.to_output
        (Pdfio.output_of_channel stdout)
        ~utf8:true
        ~parse_content:args.jsonparsecontentstreams
        ~no_stream_data:args.jsonnostreamdata
        ~decompress_streams:args.jsondecompressstreams
        ~clean_strings:args.jsoncleanstrings
        pdf
  | File filename ->
      write_output_channel ~binary:false filename
        (fun f ->
           Cpdfjson.to_output
             (Pdfio.output_of_channel f)
             ~utf8:true
             ~parse_content:args.jsonparsecontentstreams
             ~no_stream_data:args.jsonnostreamdata
             ~decompress_streams:args.jsondecompressstreams
             ~clean_strings:args.jsoncleanstrings
             pdf)

let json_to_output json = function
  | NoOutputSpecified ->
      error "json_to_output: no output name specified"
  | Stdout ->
      output_string stdout (Cpdfyojson.Safe.pretty_to_string json);
  | File filename ->
      write_output_channel ~binary:false filename
        (fun f -> output_string f (Cpdfyojson.Safe.pretty_to_string json))

let collate n (names, pdfs, ranges) =
  let ois = map ref (combine3 names pdfs ranges) in
  let nis = ref [] in
    while flatten (map (fun {contents = (_, _, r)} -> r) ois) <> [] do
      iter
        (fun ({contents = (name, pdf, range)} as r) ->
           match range with
           | [] -> ()
           | l ->
              if length l > n then
                begin
                  nis := (name, pdf, take l n)::!nis;
                  r := (name, pdf, drop l n)
                end
              else
                begin
                  nis := (name, pdf, l)::!nis;
                  r := (name, pdf, [])
                end)
        ois
    done;
    split3 (rev !nis)

let warn_prerotate range pdf =
  if not args.prerotate && not args.no_warn_rotate && not (Cpdfpage.alluprightonly range pdf) then
    Pdfe.log "Some pages in the range have non-zero rotation. \
              Consider adding -prerotate or pre-processing with -upright. \
              To silence this warning use -no-warn-rotate\n"

let prerotate range pdf =
  Cpdfpage.upright ~fast:args.fast range pdf

let check_bookmarks_mistake () =
  if args.merge_add_bookmarks_use_titles && not args.merge_add_bookmarks then
    Pdfe.log "Warning: -merge-add-bookmarks-use-titles is for use with -merge-add-bookmarks\n"

let build_enc () =
  match args.crypt_method with
  | "" -> None
  | _ ->
    (* Passwords for AES256 must be processed with SASLprep (see Cpdfsaslprep) *)
    let prepare pw =
      match args.crypt_method with
      | "AES256" | "AES256ISO" -> Cpdfsaslprep.prepare pw
      | _ -> pw
    in
    Some
      {Pdfwrite.encryption_method =
         (match args.crypt_method with
         | "40bit" -> Pdfwrite.PDF40bit
         | "128bit" -> Pdfwrite.PDF128bit
         | "AES" -> Pdfwrite.AES128bit args.encrypt_metadata
         | "AES256" -> Pdfwrite.AES256bit args.encrypt_metadata
         | "AES256ISO" -> Pdfwrite.AES256bitISO args.encrypt_metadata
         | _ -> assert false (* Pre-checked *));
       Pdfwrite.owner_password = prepare args.owner;
       Pdfwrite.user_password = prepare args.user;
       Pdfwrite.permissions = banlist_of_args ()}

let print_obj json pdf objspec =
  let obj = Cpdftweak.find_obj pdf objspec in
  let trim s = implode (rev (tl (rev (tl (explode s))))) in
    if json then
      print_string (Cpdfyojson.Safe.pretty_to_string (Cpdfjson.json_of_object ~utf8:true pdf (fun _ -> ()) ~no_stream_data:false ~parse_content:false obj))
    else
      print_endline (trim (Printf.sprintf "%S" (Pdfwrite.string_of_pdf obj)))

let extract_stream_find_obj pdf objspec =
  int_of_string objspec

let extract_stream pdf decomp objspec =
  let obj = Cpdftweak.find_obj pdf objspec in
  Pdf.getstream obj;
  if decomp then Pdfcodec.decode_pdfstream_until_unknown pdf obj;
  let data =
    match obj with
    | Pdf.Stream {contents = (_, Pdf.Got x)} -> x
    | _ -> raise (Pdf.PDFError "Stream not found")
  in
    match args.out with
    | NoOutputSpecified ->
        raise (Pdf.PDFError "No output specified. Use -o or -stdout.")
    | File outname ->
        write_output_channel outname
          (fun fh -> output_string fh (Pdfio.string_of_bytes data))
    | Stdout ->
        output_string stdout (Pdfio.string_of_bytes data)

let print_version () =
  flprint
    ("cpdf " ^ (if agpl then "AGPL " else "") ^ "Version " ^ string_of_int major_version ^ "." ^ string_of_int minor_version ^ (if minor_minor_version = 0 then "" else "." ^ string_of_int minor_minor_version) ^ " " ^ version_date ^ " https://www.coherentpdf.com/\n-help for help." ^ "\n")
    
let remove_article_threads pdf =
  Cpdfutil.remove_dict_entry pdf "/Threads" None

(* Remove top-level form, and all Widget annotations, and all references to
   them. This leaves the fields unreferenced, so they (and their values) are
   not written. *)
let remove_acroform pdf =
  ignore (Pdf.remove_chain pdf ["/Root"; "/AcroForm"]);
  ignore (Pdf.remove_chain pdf ["/Root"; "/NeedsRendering"]);
  let widgets = ref [] in
    Pdf.objiter (fun i o -> if Pdf.lookup_direct pdf "/Subtype" o = Some (Pdf.Name "/Widget") then widgets =| i) pdf;
    Cpdfredact.remove_references pdf (hashset_of_list !widgets);
    iter (Pdf.removeobj pdf) !widgets

let remove_page_piece pdf =
  Cpdfutil.remove_dict_entry pdf "/PieceInfo" None

let remove_search_index pdf =
  ignore (Pdf.remove_chain pdf ["/Root"; "/PieceInfo"; "/SearchIndex"])

let remove_output_intents pdf =
  Cpdfutil.remove_dict_entry pdf "/OutputIntents" None

let remove_web_capture pdf =
  Cpdfutil.remove_dict_entry pdf "/SpiderInfo" None;
  Cpdfutil.remove_dict_entry pdf "/IDS" None;
  Cpdfutil.remove_dict_entry pdf "/URLS" None

let remove_procsets pdf =
  Cpdfutil.remove_dict_entry pdf "/ProcSet" None

(* First, simplistic version. Look through all objects, to locate /FT/Sig
  anywhere. Then assume /V in same dicitonary (smashed widget/field?). Then
  print /Type, /Filter, /SubFilter, /Name. *)
let show_digital_signature_info pdf json =
  let sigs = ref [] in
    Pdf.objiter
      (fun i obj ->
         match Pdf.lookup_direct pdf "/FT" obj with
         | Some (Pdf.Name "/Sig") ->
             begin match Pdf.lookup_direct pdf "/V" obj with
             | Some d ->
                 let sigtype =
                   match Pdf.lookup_direct pdf "/Type" d with
                   | Some (Pdf.Name n) -> n
                   | _ -> "Sig"
                 in
                 let sigfilter =
                   match Pdf.lookup_direct pdf "/Filter" d with
                   | Some (Pdf.Name n) -> n
                   | _ -> "" 
                 in
                 let sigsubfilter =
                   match Pdf.lookup_direct pdf "/SubFilter" d with
                   | Some (Pdf.Name n) -> n
                   | _ -> "" 
                 in
                 let signame =
                   match Pdf.lookup_direct pdf "/Name" d with
                   | Some (Pdf.String s) ->
                       (* We saw a file with FFFE instead of FEFF. *)
                       begin try Pdftext.utf8_of_pdfdocstring s with _ -> "" end
                   | _ -> ""
                 in
                   sigs =| (sigtype, sigfilter, sigsubfilter, signame)
             | _ -> ()
             end
         | _ -> ())
      pdf;
    if json then
      let mkjson (t, f, sf, n) =
        `Assoc [("/Type", `String t);
                ("/Filter", `String f);
                ("/SubFilter", `String sf);
                ("/Name", `String n)]
      in
        flprint (Cpdfyojson.Safe.pretty_to_string (`List (map mkjson !sigs))) 
    else
      iter
        (fun (sigtype, sigfilter, sigsubfilter, signame) ->
           Printf.printf "%s, %s, %s, %s\n" sigtype sigfilter sigsubfilter signame)
        !sigs

let sanitize pdf =
  let pdf = Cpdfattach.remove_attached_files pdf in
  Cpdfutil.progress_line "*** Removing page comments";
  let pdf = Cpdftweak.remove_page_comments pdf in
  Cpdfjs.remove_javascript pdf;
  let pdf = Cpdfmetadata.remove_all_metadata pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/Title", Pdf.String "", 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/Author", Pdf.String "", 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/Subject", Pdf.String "", 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/Keywords", Pdf.String "", 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/Creator", Pdf.String "", 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/Producer", Pdf.String "", 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/CreationDate", Pdf.String (Cpdfmetadata.expand_date "now"), 0) pdf in
  let pdf = Cpdfmetadata.set_pdf_info ("/ModDate", Pdf.String (Cpdfmetadata.expand_date "now"), 0) pdf in
  Cpdfutil.remove_dict_entry pdf "/Thumb" None;
  Cpdfutil.progress_line "*** Removing link annotations";
  let pdf = Cpdfannot.remove_annotations ~subtypes:[Pdfannot.Link] (ilist 1 (Pdfpage.endpage pdf)) pdf in
  Cpdfutil.progress_line "*** Removing invisible text";
  let pdf = Cpdfremovetext.remove_all_text ~only_invisible:true (ilist 1 (Pdfpage.endpage pdf)) pdf in
    pdf

(* Main function *)
(* Operations which may be written as an incremental update (-update). An update
can only add to the file, so it is refused for operations whose result it cannot
represent correctly:
 - those which remove data, such as redaction, since the data would remain in
   the earlier revision, recoverable with -revision;
 - those which change encryption, since earlier revisions would keep the old;
 - those which change streams in a way not visible to the update writer, or
   change parts of the file an update cannot, such as its header;
 - those which build a new document, such as merging or splitting.
Each operation here has been tested to give, with -update, the same document as
without. Add a new one only after testing it the same way. *)
let allowed_with_update = function
  | None -> true
  | Some op ->
      match op with
      | Rotate _ | Rotateby _ | RotateContents _ | Upright | VFlip | HFlip
      | Shift | ShiftBoxes | Scale | ScaleToFit | ScaleContents _ | Stretch
      | CenterToFit | Crop | Trim | Bleed | Art | MediaBox | CopyBox | HardBox _
      | RemoveCrop | RemoveArt | RemoveTrim | RemoveBleed | UserUnits _
      | AddText _ | AddRectangle | ThinLines _ | BlackText | BlackLines | BlackFills
      | PadBefore | PadAfter | PadEvery _ | PadMultiple _ | PadMultipleBefore _
      | SetAuthor _ | SetTitle _ | SetSubject _ | SetKeywords _ | SetCreate _
      | SetModify _ | SetCreator _ | SetProducer _ | SetTrapped | SetUntrapped
      | SetMetadata _ | SetMetadataDate _ | CreateMetadata | SetLanguage _
      | SetPageLayout _ | SetPageMode _ | SetNonFullScreenPageMode _
      | HideToolbar _ | HideMenubar _ | HideWindowUI _ | FitWindow _
      | CenterWindow _ | DisplayDocTitle _ | Presentation
      | OpenAtPage _ | OpenAtPageFit _ | OpenAtPageCustom _
      | AddPageLabels | AddPageLabelsJSON _ | RemovePageLabels
      | AddBookmarks _ | BookmarksOpenToLevel _
      | AddAnnotation | AttachFile _ | AddAttachedFilesJSON _ -> true
      | _ -> false

(* The operations of each part of an AND chain so far. Every one must be allowed
for a final -update, since the document is passed along in memory. *)
let ops_in_chain = ref []

let check_update () =
  ops_in_chain := args.op :: !ops_in_chain;
  if args.update then
    begin
      if args.squeeze then error "-squeeze cannot be used with -update";
      match List.find_opt (fun op -> not (allowed_with_update op)) !ops_in_chain with
      | Some (Some op) ->
          error
            (Printf.sprintf
               "-update cannot be used with operation %s. Incremental updates are allowed only for operations which add to or alter a document in place. Not for those which remove data (it would remain in the earlier revision), change encryption, or build a new document."
               (string_of_op op))
      | _ -> ()
    end

(* -raw applies only to the text of -add-text and the format of extracted
images. We cannot check when parsing it, since the operation may follow. *)
let check_raw () =
  if args.raw then
    match args.op with
    | Some (AddText _ | ExtractImages | ExtractSingleImage _) -> ()
    | _ -> Pdfe.log "Warning: -raw is supported only with -add-text, -extract-images and -extract-single-image, and is ignored.\n"

let rec go () =
  check_bookmarks_mistake ();
  check_update ();
  begin match args.op with None -> () | Some op -> Cpdfutil.progress_line (Printf.sprintf "*** Operation %s" (string_of_op op)) end;
  match args.op with
  | Some Version -> print_version ()
  | None | Some Merge ->
      begin match args.out, args.inputs with
      | _, (_::_ as inputs) ->
          let op = match inputs with [_] -> None | _ -> Some Merge in
            let names, ranges, rotations, _, _, _ = split6 inputs in
              let pdfs = map2 (fun i -> get_pdf_from_input_kind i op) inputs names in
                (* If at least one file had object streams and args.preserve_objstm is true, set -objstm-create *)
                if args.preserve_objstm then
                  iter
                   (fun pdf ->
                       if Hashtbl.length pdf.Pdf.objects.Pdf.object_stream_ids > 0
                         then args.create_objstm <- true)
                    pdfs;
                begin match pdfs with
                | [pdf] ->
                    if hd ranges <> "all" then
                      let range = parse_pagespec pdf (hd ranges) in
                        let newpdf = Pdfpage.pdf_of_pages ~process_struct_tree:args.process_struct_trees ~retain_numbering:args.retain_numbering pdf range in
                          write_pdf false newpdf
                    else
                        write_pdf false pdf
                | _ ->
                    (* We check permissions. A merge is allowed if each file
                     included was (a) not encrypted (detected by the absence of
                     saved encryption information in the PDF, or (b) decrypted using
                     the owner password (stored in the input) *)
                    if
                      (not args.debugforce) &&
                      (not
                        (fold_left ( && ) true
                          (map2
                            (fun (_, _, _, _, was_dec_with_owner, _) pdf ->
                               !was_dec_with_owner || pdf.Pdf.saved_encryption = None)
                            inputs
                            pdfs)))
                    then
                      soft_error "Merge requires the owner password for all encrypted files, or -decrypt-force."
                    else
                      (* -recrypt re-encrypts the output as the one encrypted
                      input was encrypted. If more than one is encrypted, which
                      to use would be ambiguous. Whether any input was
                      encrypted is found here, since args.was_encrypted
                      describes only the file read last. *)
                      let encrypted =
                        keep (fun (_, pdf) -> pdf.Pdf.saved_encryption <> None) (combine inputs pdfs)
                      in
                      args.was_encrypted <- encrypted <> [];
                      if args.recrypt && length encrypted > 1 then
                        soft_error "Cannot use -recrypt when merging more than one encrypted file.";
                      let pdfs =
                        if args.merge_add_bookmarks then
                          map2
                            (fun filename pdf -> Cpdfbookmarks.add_bookmark_title filename args.merge_add_bookmarks_use_titles pdf)
                            (map (function InFile s -> s | StdIn -> "" | AlreadyInMemory (_, s) -> s) names)
                            pdfs
                        else
                          pdfs
                      in
                      (* If args.keep_this_id is set, change the ID to the one from the kept one *)
                      let rangenums = map2 parse_pagespec pdfs ranges in
                        (* At this point, we have the information for collation. *)
                        let names = map string_of_input_kind names in
                        let names, pdfs, rangenums =
                          (if args.collate > 0 then collate args.collate else Fun.id) (names, pdfs, rangenums)
                        in
                        let outpdf =
                          Pdfmerge.merge_pdfs
                            args.retain_numbering args.remove_duplicate_fonts ~process_struct_trees:args.process_struct_trees
                            ~add_toplevel_document:(args.subformat = Some Cpdfua.PDFUA2) names pdfs rangenums
                        in
                          if args.remove_duplicate_streams then Pdfmerge.remove_duplicate_fonts outpdf; (* JBIG2 Globals *)
                          begin match encrypted with
                          | [(input, pdf)] when args.recrypt ->
                              Cpdfutil.copy_encryption ~from:pdf outpdf;
                              recrypt_input := Some input
                          | _ -> ()
                          end;
                          write_pdf false outpdf
                  end
      | _ ->
          match args.op with
          | Some Merge ->
              error "Merge: Must specify one output and at least one input"
          | None ->
              error "Must specify one output and at least one input"
          | _ -> assert false
      end
  | op ->
  match unopt op with
  | Version | Merge -> ()
  | CopyFont fromfile ->
      begin match args.inputs, args.out with
      | (_, pagespec, u, o, _, _)::_, _ ->
          let pdf = get_single_pdf (Some (CopyFont fromfile)) false
          and frompdf = read_secondary_pdf ~user_pw:u ~owner_pw:o fromfile in
            let range = parse_pagespec pdf pagespec in
              let copyfontname =
                match args.copyfontname with
                | Some x -> x
                | None -> failwith "copy_font: no font name given"
              in
                let outpdf = Cpdffont.copy_font frompdf copyfontname args.copyfontpage range pdf in
                  write_pdf true outpdf
      | _ -> error "copyfont: must supply an input file"
      end
  | RemoveFonts ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some RemoveFonts) false in
            write_pdf true (Cpdffont.remove_fonts pdf)
      | _ -> error "remove fonts: must supply an input file"
      end
  | ExtractFontFile spec ->
      begin match args.inputs, args.out with
      | (_, pagespec, u, o, _, _)::_, File filename ->
          let pdf = get_single_pdf (Some (ExtractFontFile spec)) false in
            begin match split_page_and_font spec with
            | Some (page, name) ->
                Cpdffont.extract_fontfile (parse_single_page "extract font" pdf page) name filename pdf
            | None -> error "extract font: bad specification"
            end
      | _ -> error "extract fontfile: bad command line: must supply an input file"
      end 
  | CountPages ->
      begin match args.inputs with
       [(ik, _, _, _, _, _) as input] ->
         let pdf = get_pdf_from_input_kind ~read_lazy:true ~decrypt:false input (Some CountPages) ik in
           output_page_count pdf
      | _ -> raise (Arg.Bad "CountPages: must have a single input file only")
      end
  | Clean ->
      let pdf' = get_single_pdf (Some Clean) false in
        write_pdf false pdf'
  | Info ->
      let read_input read_lazy =
        match args.inputs with
        | (InFile inname, _, u, o, _, revision) as input::_ ->
            let pdf =
              try
                if read_lazy
                  then pdfread_pdf_of_channel_lazy ?revision (optstring u) (optstring o) (open_in_bin inname)
                  else pdfread_pdf_of_file ?revision (optstring u) (optstring o) inname
              with
                Pdf.PDFError s when s = bad_revision_string -> bad_revision ?revision inname
            in
              pdf, inname, input
        | (StdIn, _, u, o, _, revision) as input::_ -> pdf_of_stdin ?revision u o, "", input
        | (AlreadyInMemory (pdf, _), _, _, _, _, _) as input::_ -> pdf, "", input
        | _ -> raise (Arg.Bad "cpdf: No input specified.\n")
      in
      (* Nothing is printed until everything has been gathered, so that if a lazy
         read of a damaged file fails we can read it again eagerly without
         having printed anything twice. *)
      let printed = ref false in
      let info read_lazy =
        let pdf, inname, input = read_input read_lazy in
        let json = ref [] in
        let text = Buffer.create 256 in
        let encryption = getencryption pdf in
        let permissions = Pdfread.permissions pdf in
        let permissions_text = getpermissions pdf in
        let lin =
          if inname <> ""
            then Pdfread.is_linearized (Pdfio.input_of_channel (open_in_bin inname))
            else pdf.Pdf.was_linearized
        in
        let objstm = Hashtbl.length pdf.Pdf.objects.Pdf.object_stream_ids > 0 in
        let ida, idb =
          match Pdf.lookup_direct pdf "/ID" pdf.Pdf.trailerdict with
          | Some (Pdf.Array [Pdf.String s; Pdf.String s']) ->
              (Pdfwrite.make_hex_pdf_string s, Pdfwrite.make_hex_pdf_string s')
          | _ -> "", ""
        in
        let fixid s = implode (rev (tl (rev (tl (explode s))))) in
        if args.format_json then
          begin
            json =| ("Encryption", `String encryption);
            json =| ("Permissions", `List (map (fun p -> `String (string_of_permission p)) permissions));
            json =| ("Linearized", `Bool lin);
            json =| ("Object streams", `Bool objstm);
            json =| ("ID", if ida ^ idb = "" then `Null else `List [`String (fixid ida); `String (fixid idb)])
          end
        else
          begin
            Printf.bprintf text "Encryption: %s\n" encryption;
            Printf.bprintf text "Permissions: %s\n" permissions_text;
            Printf.bprintf text "Linearized: %b\n" lin;
            Printf.bprintf text "Object streams: %b\n" objstm;
            if ida ^ idb = ""
              then Printf.bprintf text "ID: None\n"
              else Printf.bprintf text "ID: %s %s\n" ida idb
          end;
        (* Decryption may fail and exit, so print what we have first. If a
           second, eager, read follows, it does not print this again. *)
        if Pdfcrypt.is_encrypted pdf && not !printed then
          begin
            print_string (Buffer.contents text);
            flush stdout;
            printed := true
          end;
        let pdf = decrypt_if_necessary input (Some Info) pdf in
          if args.format_json then
            begin
              Cpdfmetadata.output_info ~json args.output_unit pdf;
              Cpdfmetadata.output_xmp_info ~json args.output_unit pdf;
              flprint (Cpdfyojson.Safe.pretty_to_string (`Assoc (rev !json)))
            end
          else
            begin
              (* Gather once without printing, to visit every object the
                 printing will. *)
              let probe = ref [] in
                Cpdfmetadata.output_info ~json:probe args.output_unit pdf;
                Cpdfmetadata.output_xmp_info ~json:probe args.output_unit pdf;
                if not !printed then print_string (Buffer.contents text);
                Cpdfmetadata.output_info args.output_unit pdf;
                Cpdfmetadata.output_xmp_info args.output_unit pdf
            end
      in
        begin match args.inputs with
        | (InFile _, _, _, _, _, _)::_ ->
            begin try info true with e when lazy_read_failed e -> info false end
        | _ -> info false
        end
  | PageInfo ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf args.op true in
            let range = parse_pagespec pdf pagespec in
              Cpdfpage.output_page_info ~json:args.format_json args.output_unit pdf range
      | _ -> error "list-bookmarks: bad command line: no input file"
      end
  | Metadata ->
      Cpdfmetadata.print_metadata (get_single_pdf (Some Metadata) true)
  | Fonts ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some Fonts) true in
          let range = parse_pagespec pdf pagespec in
            Cpdffont.print_fonts ~json:args.format_json pdf range
      | _ -> error "-list-fonts: bad command line: no input file"
      end
  | ListBookmarks ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
        let pdf = get_single_pdf args.op true in
          let range = parse_pagespec pdf pagespec in
            Cpdfbookmarks.list_bookmarks ~json:args.format_json ~json_preserve_actions:args.preserve_actions range pdf (Pdfio.output_of_channel stdout);
            flush stdout
      | _ -> error "list-bookmarks: bad command line: no input file"
      end
  | Crop ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some Crop) false in
            let xywhlist = Cpdfcoord.parse_rectangles pdf args.rectangle in
              let range = parse_pagespec pdf pagespec in
                let pdf = Cpdfpage.crop_pdf xywhlist pdf range in
                  write_pdf false pdf
      | _ -> error "crop: bad command line: no input file"
      end
  | Art ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some Art) false in
            let xywhlist = Cpdfcoord.parse_rectangles pdf args.rectangle in
              let range = parse_pagespec pdf pagespec in
                let pdf = Cpdfpage.crop_pdf ~box:"/ArtBox" xywhlist pdf range in
                  write_pdf false pdf
      | _ -> error "art: bad command line: no input file"
      end
  | Bleed ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some Bleed) false in
            let xywhlist = Cpdfcoord.parse_rectangles pdf args.rectangle in
              let range = parse_pagespec pdf pagespec in
                let pdf = Cpdfpage.crop_pdf ~box:"/BleedBox" xywhlist pdf range in
                  write_pdf false pdf
      | _ -> error "bleed: bad command line: no input file"
      end
  | Trim ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some Trim) false in
            let xywhlist = Cpdfcoord.parse_rectangles pdf args.rectangle in
              let range = parse_pagespec pdf pagespec in
                let pdf = Cpdfpage.crop_pdf ~box:"/TrimBox" xywhlist pdf range in
                  write_pdf false pdf
      | _ -> error "trim: bad command line: no input file"
      end
  | MediaBox ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some MediaBox) false in
            let xywhlist = Cpdfcoord.parse_rectangles pdf args.rectangle in
              let range = parse_pagespec pdf pagespec in
                let pdf = Cpdfpage.set_mediabox xywhlist pdf range in
                  write_pdf false pdf
      | _ -> error "set media box: bad command line: no input file"
      end
  | UserUnits u ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf args.op false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.set_user_units ~keepversion:args.keepversion u pdf range in
                write_pdf false pdf
      | _ -> error "user units: bad command line: no input file"
      end
  | HardBox box ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some (HardBox box)) false in
          let range = parse_pagespec pdf pagespec in
            let pdf = Cpdfpage.hard_box pdf range box args.mediabox_if_missing args.fast in
              write_pdf false pdf
      | _ -> error "hard box: bad command line: no input file"
      end
  | CopyBox ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some CopyBox) false in
            let range = parse_pagespec pdf pagespec in
              let f, t =
                begin match args.frombox, args.tobox with
                | Some f, Some t -> f, t
                | _ -> error "Copy box: no tobox or no frombox specified"
                end
              in
                let pdf = Cpdfpage.copy_box f t args.mediabox_if_missing pdf range in
                  write_pdf false pdf
      | _ -> error "Copy Box: bad command line: no input file"
      end
  | Decompress ->
      let pdf = get_single_pdf (Some Decompress) false in
      let content_stream_object_numbers =
        if args.decompress_just_content then
          let t = Hashtbl.create 256 in
          Pdf.objiter
            (fun i obj ->
              begin match Pdf.lookup_immediate "/Contents" obj with
              | Some (Pdf.Indirect i) -> Hashtbl.replace t i ()
              | Some (Pdf.Array a) -> iter (function Pdf.Indirect i -> Hashtbl.replace t i () | _ -> ()) a
              | _ -> ()
              end;
              begin match Pdf.lookup_direct pdf "/Subtype" obj with
              | Some (Pdf.Name "/Form") -> Hashtbl.replace t i ()
              | _ -> ()
              end)
            pdf;
            t
        else
          null_hash ()
      in
        let jbig2dec = match args.path_to_jbig2dec with "" -> None | s -> Some s in
          begin if args.decompress_just_content then
            begin
            (* Do the Flate stage in parallel first. Results are unchanged. *)
            Pdfcodec.predecode_flate pdf
              (map
                (fun (i, _) -> try Pdf.direct pdf (Pdf.Indirect i) with _ -> Pdf.Null)
                (list_of_hashtbl content_stream_object_numbers));
            iter
              (fun (i, _) ->
                 try Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf (Pdf.Indirect i) with
                   e -> Pdfe.log (Printf.sprintf "Decode failure: %s. Carrying on...\n" (Printexc.to_string e)))
              (list_of_hashtbl content_stream_object_numbers)
            end
          else
            begin
            Pdfcodec.predecode_flate pdf (Cpdfsqueeze.streams_of_pdf pdf);
            Pdf.iter_stream
              (function stream ->
                 try Pdfcodec.decode_pdfstream_until_unknown ?jbig2dec pdf stream with
                   e -> Pdfe.log (Printf.sprintf "Decode failure: %s. Carrying on...\n" (Printexc.to_string e)); ())
              pdf
            end
          end;
          write_pdf ~is_decompress:true false pdf
  | Compress ->
      let pdf = get_single_pdf (Some Compress) false in
        if args.remove_duplicate_streams then
          Pdfmerge.remove_duplicate_fonts pdf;
        write_pdf false (Cpdfsqueeze.recompress_pdf pdf)
  | RemoveCrop ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some RemoveCrop) false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.remove_cropping_pdf pdf range in
                write_pdf false pdf
      | _ -> error "remove-crop: bad command line: no input file"
      end
  | RemoveArt ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some RemoveArt) false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.remove_art_pdf pdf range in
                write_pdf false pdf
      | _ -> error "remove-crop: bad command line: no input file"
      end
  | RemoveTrim ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some RemoveTrim) false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.remove_trim_pdf pdf range in
                write_pdf false pdf
      | _ -> error "remove-crop: bad command line: no input file"
      end
  | RemoveBleed ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf (Some RemoveBleed) false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.remove_bleed_pdf pdf range in
                write_pdf false pdf
      | _ -> error "remove-crop: bad command line: no input file"
      end
  | Rotate _ | Rotateby _ ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf args.op false in
            let range = parse_pagespec pdf pagespec in
              let rotate =
                match args.op with
                | Some (Rotate i) -> Cpdfpage.rotate_pdf i
                | Some (Rotateby i) -> Cpdfpage.rotate_pdf_by i
                | _ -> assert false
              in
                let pdf = rotate pdf range in
                  write_pdf false pdf
      | _ -> error "rotate: bad command line: no input file"
      end
  | RotateContents a ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf args.op false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.rotate_contents ~fast:args.fast a pdf range in
                write_pdf false pdf
      | _ -> error "rotate-contents: bad command line: no input file"
      end
  | Upright ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf args.op false in
            let range = parse_pagespec pdf pagespec in
              let pdf = Cpdfpage.upright ~fast:args.fast range pdf in
                write_pdf false pdf
      | _ -> error "rotate-contents: bad command line: no input file"
      end
  | (VFlip | HFlip) as flip ->
      begin match args.inputs, args.out with
      | (_, pagespec, _, _, _, _)::_, _ ->
          let pdf = get_single_pdf args.op false in
            let range = parse_pagespec pdf pagespec in
              let pdf = 
                if flip = VFlip
                  then Cpdfpage.vflip_pdf ~fast:args.fast pdf range
                  else Cpdfpage.hflip_pdf ~fast:args.fast pdf range
              in
                write_pdf false pdf
      | _ -> error "flip: bad command line: no input file"
      end
  | (SetAuthor _ | SetTitle _ | SetSubject _ | SetKeywords _
    | SetCreate _ | SetModify _ | SetCreator _ | SetProducer _
    | SetTrapped | SetUntrapped) as op ->
      let key, value, version  =
        let f = Pdftext.pdfdocstring_of_utf8 in
          match op with
          | SetAuthor s -> "/Author", Pdf.String (f s), 0
          | SetTitle s -> "/Title", Pdf.String (f s), 1
          | SetSubject s -> "/Subject", Pdf.String (f s), 1
          | SetKeywords s -> "/Keywords", Pdf.String (f s), 1
          | SetCreate s -> "/CreationDate", Pdf.String (Cpdfmetadata.expand_date s), 0
          | SetModify s -> "/ModDate", Pdf.String (Cpdfmetadata.expand_date s), 0
          | SetCreator s -> "/Creator", Pdf.String (f s), 0
          | SetProducer s -> "/Producer", Pdf.String (f s), 0
          | SetTrapped -> "/Trapped", Pdf.Boolean true, 3
          | SetUntrapped -> "/Trapped", Pdf.Boolean false, 3
          | _ -> assert false
      in
        let pdf = get_single_pdf args.op false in
          let version = if args.keepversion || pdf.Pdf.major > 1 then pdf.Pdf.minor else version in
            write_pdf false
              (Cpdfmetadata.set_pdf_info 
                 ~xmp_also:args.alsosetxml
                 ~xmp_just_set:args.justsetxml
                 ~xmp_create:args.createxml
                 ~keepversion:args.keepversion
                 (key, value, version) pdf)
  | SetMetadataDate date ->
      write_pdf false (Cpdfmetadata.set_metadata_date ~keepversion:args.keepversion (get_single_pdf args.op false) date)
  | (HideToolbar _ | HideMenubar _ | HideWindowUI _
     | FitWindow _ | CenterWindow _ | DisplayDocTitle _) as op ->
      begin match args.out with
      | _ ->
        let key, value, version =
          match op with
          | HideToolbar s -> "/HideToolbar", Pdf.Boolean s, 0
          | HideMenubar s -> "/HideMenubar", Pdf.Boolean s, 0
          | HideWindowUI s -> "/HideWindowUI", Pdf.Boolean s, 0
          | FitWindow s -> "/FitWindow", Pdf.Boolean s, 0
          | CenterWindow s -> "/CenterWindow", Pdf.Boolean s, 0
          | DisplayDocTitle s -> "/DisplayDocTitle", Pdf.Boolean s, 4
          | _ -> assert false
        in
      let pdf = get_single_pdf args.op false in
     let version = if args.keepversion || pdf.Pdf.major > 1 then pdf.Pdf.minor else version in
          write_pdf false (Cpdfmetadata.set_viewer_preference (key, value, version) pdf)
      end
  | OpenAtPage str ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf str in
      let n = match range with [x] -> x | _ -> error "open_at_page: range does not specify single page" in
        write_pdf false (Cpdfmetadata.set_open_action pdf false n)
  | OpenAtPageFit str ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf str in
      let n = match range with [x] -> x | _ -> error "open_at_page_fit: range does not specify single page" in
        write_pdf false (Cpdfmetadata.set_open_action pdf true n)
  | OpenAtPageCustom dest ->
      let pdf = get_single_pdf args.op false in
        write_pdf false (Cpdfmetadata.set_open_action ~dest pdf true 1)
  | SetMetadata metadata_file ->
      write_pdf false (Cpdfmetadata.set_metadata args.keepversion metadata_file (get_single_pdf args.op false))
  | SetVersion v ->
      let pdf = get_single_pdf args.op false in
      let pdf =
        if v >= 10
          then {pdf with Pdf.major = 2; Pdf.minor = v - 10}
          else {pdf with Pdf.major = 1; Pdf.minor = v}
      in
         write_pdf false pdf
  | SetPageLayout s ->
      write_pdf false (Cpdfmetadata.set_page_layout (get_single_pdf args.op false) s)
  | SetPageMode s ->
      write_pdf false (Cpdfmetadata.set_page_mode (get_single_pdf args.op false) s)
  | SetNonFullScreenPageMode s ->
      write_pdf false (Cpdfmetadata.set_non_full_screen_page_mode (get_single_pdf args.op false) s)
  | Split ->
      begin match args.inputs, args.out with
        | [(f, ranges, _, _, _, _)], File output_spec ->
            let pdf =
              (* Parse every object now, so that a damaged file fails before
                 any part is written. Stream data stays unread. *)
              try
                let pdf = get_single_pdf args.op true in
                  Pdf.objiter (fun _ _ -> ()) pdf;
                  pdf
              with
                e when lazy_read_failed e -> get_single_pdf ~reread:true args.op false
            in
            let enc = build_enc () in
              drop_struct_tree_for_split pdf;
              if args.preserve_objstm then args.create_objstm <- true; (* For split, always create if preserving *)
              split_pdf
                enc args.original_filename args.chunksize
                ~squeeze:args.squeeze output_spec pdf
        | [_], Stdout -> error "Split: Can't split to standard output"
        | [_], NoOutputSpecified -> error "Split: No output format specified"
        | [], _ -> error "Split: No input files"
        | _ -> error "Split: Too many input files"
      end
  | SplitOnBookmarks level ->
      begin match args.out with
        | File output_spec ->
            let pdf = get_single_pdf args.op false in
            let enc = build_enc () in
              drop_struct_tree_for_split pdf;
              args.create_objstm <- args.preserve_objstm;
              split_at_bookmarks
                enc args.original_filename ~squeeze:args.squeeze level output_spec pdf
        | Stdout -> error "Can't split to standard output"
        | NoOutputSpecified -> error "Split: No output format specified"
      end
  | SplitMax s ->
      begin match args.out with
        | File output_spec ->
            let pdf = get_single_pdf args.op false in
            let enc = build_enc () in
              drop_struct_tree_for_split pdf;
              args.create_objstm <- args.preserve_objstm;
              split_max enc args.original_filename ~squeeze:args.squeeze output_spec s pdf
        | Stdout -> error "Can't split to standard output"
        | NoOutputSpecified -> error "Split: No output format specified"
      end
  | Spray ->
      begin match args.inputs, args.out with
        | (_, pagespec, _, _, _, _)::_, File output_spec ->
            let pdf = get_single_pdf args.op false in
            let range = ref (parse_pagespec pdf pagespec) in
            let enc = build_enc () in
            let pagenums = map ref (many [] (length !spray_outputs)) in
            let n = ref 0 in
            while !range <> [] do
              List.nth pagenums (!n mod (length !spray_outputs)) =| hd !range;
              range := tl !range;
              n += 1;
            done;
            let names = rev !spray_outputs in
              iter (fun x -> if !x = [] then error "Spray: must have at least one page for each output") pagenums;
              drop_struct_tree_for_split pdf;
              args.create_objstm <- args.preserve_objstm;
              fast_write_split_pdfs ~names enc 0 args.original_filename args.squeeze output_spec pdf (map rev (map (!) pagenums)) (Pdfpage.pages_of_pagetree pdf)
        | _, Stdout -> error "Can't spray to standard output"
        | _, NoOutputSpecified -> error "Spray: No output format specified"
        | _, _ -> error "Spray: no input"
      end
  | Presentation ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          let pdf' =
            Cpdfpresent.presentation
              range
              args.transition args.duration args.horizontal
              args.inward args.direction args.effect_duration pdf
          in
            pdf.Pdf.minor <- if args.keepversion || pdf.Pdf.major > 1 then pdf.Pdf.minor else max pdf.Pdf.minor 1;
            write_pdf false pdf'
  | ChangeId ->
      if args.recrypt then
        soft_error "Cannot recrypt with change id: an id is part of encryption information";
      begin match args.inputs, args.out with
      | [(k, _, _, _, _, _) as input], File s ->
          let pdf = get_pdf_from_input_kind input args.op k in
            write_pdf true pdf
      | [(k, _, _, _, _, _) as input], Stdout ->
          let pdf = get_pdf_from_input_kind input args.op k in
            write_pdf true pdf
      | _ -> error "ChangeId: exactly one input file and output file required."
      end
  | RemoveId ->
      if args.recrypt then
        soft_error "Cannot recrypt with remove id: an id is part of encryption information";
      let pdf = get_single_pdf args.op false in
        pdf.Pdf.trailerdict <- Pdf.remove_dict_entry pdf.Pdf.trailerdict "/ID";
        write_pdf false pdf
  | CopyId getfrom ->
      if args.recrypt then
        soft_error "Cannot recrypt with copy id: an id is part of encryption information";
      begin match args.inputs with
      | [(k, _, u, o, _, _) as input] ->
          let copyfrom = pdfread_pdf_of_file (optstring u) (optstring o) getfrom in
          let pdf = get_pdf_from_input_kind input args.op k in
            begin match Pdf.lookup_direct copyfrom "/ID" copyfrom.Pdf.trailerdict with
            | None ->
                Pdfe.log "Warning: Source PDF file has no /ID entry to copy from\n";
                write_pdf false pdf
            | Some _ ->
                write_pdf false (Cpdfmetadata.copy_id args.keepversion copyfrom pdf)
            end
      | _ -> error "copy-id: No input file specified"
      end
  | ThinLines w ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdftweak.thinlines range w pdf)
  | BlackText ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdftweak.blacktext args.color range pdf)
  | BlackLines ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdftweak.blacklines args.color range pdf)
  | BlackFills ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdftweak.blackfills args.color range pdf)
  | RemoveAnnotations ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdfannot.remove_annotations ~subtypes:args.annotation_subtypes ~subtypes_no:args.annotation_no_subtypes range pdf)
  | CopyAnnotations getfrom ->
      begin match args.inputs with
      | [(k, _, u, o, _, _) as input] ->
          let input_pdf = get_pdf_from_input_kind input args.op k in
          let range = parse_pagespec input_pdf (get_pagespec ()) in
            Cpdfannot.copy_annotations
              range
              (read_secondary_pdf ~user_pw:u ~owner_pw:o getfrom)
              input_pdf;
            write_pdf false input_pdf
      | _ -> error "copy-annotations: No input file specified"
      end
  | SetAnnotations json ->
      let data = Pdfio.input_of_channel (open_in_bin json) in
      let pdf = get_single_pdf args.op false in
        Cpdfannot.set_annotations_json pdf data;
        write_pdf false pdf
  | ListAnnotations ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
        if args.format_json then
          flprint (Pdfio.string_of_bytes (Cpdfannot.get_annotations_json ~subtypes:args.annotation_subtypes ~subtypes_no:args.annotation_no_subtypes pdf range))
        else
          Cpdfannot.list_annotations range pdf
  | Shift ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let dxdylist = Cpdfcoord.parse_coordinates pdf args.coord in
        write_pdf false (Cpdfpage.shift_pdf ~fast:args.fast dxdylist pdf range)
  | ShiftBoxes ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let dxdylist = Cpdfcoord.parse_coordinates pdf args.coord in
        write_pdf false (Cpdfpage.shift_boxes dxdylist pdf range)
  | Scale ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let sxsylist = Cpdfcoord.parse_coordinates pdf args.coord in
        write_pdf false (Cpdfpage.scale_pdf ~fast:args.fast sxsylist pdf range)
  | ScaleToFit ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          warn_prerotate range pdf;
          let pdf = if args.prerotate then prerotate range pdf else pdf in
          let xylist = Cpdfcoord.parse_coordinates pdf args.coord in
          let pdf = if args.scale_to_fit_rotate <> 0 then Cpdfpage.scale_to_fit_rotate ~fast:args.fast xylist args.scale_to_fit_rotate pdf range else pdf in
            write_pdf false (Cpdfpage.scale_to_fit_pdf ~fast:args.fast args.position args.scale xylist args.op pdf range)
  | Stretch ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          warn_prerotate range pdf;
          let pdf = if args.prerotate then prerotate range pdf else pdf in
          let xylist = Cpdfcoord.parse_coordinates pdf args.coord in
            write_pdf false (Cpdfpage.stretch ~fast:args.fast xylist pdf range)
  | CenterToFit ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          warn_prerotate range pdf;
          let pdf = if args.prerotate then prerotate range pdf else pdf in
          let xylist = Cpdfcoord.parse_coordinates pdf args.coord in
            write_pdf false (Cpdfpage.center_to_fit xylist pdf range)
  | ScaleContents scale ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdfpage.scale_contents ~fast:args.fast args.position scale pdf range)
  | ListAttachedFiles ->
      let pdf = get_single_pdf args.op false in
        let attachments = Cpdfattach.list_attached_files pdf in
        if args.format_json then
          let json_of_attachment a =
            `Assoc ([("Page", `Int a.Cpdfattach.pagenumber);
                     ("Name", `String a.Cpdfattach.name);
                     ("Description", match a.Cpdfattach.description with None -> `Null | Some s -> `String s);
                     ("Relationship", match a.Cpdfattach.relationship with None -> `Null | Some s -> `String s)]
                   @
                    if args.include_data then [("Data", `String (string_of_bytes (a.Cpdfattach.data ())))] else [])
          in
            let json =
              `List (map json_of_attachment attachments)
            in
              flprint (Cpdfyojson.Safe.pretty_to_string json)
        else
          begin
            iter
              (fun a ->
                 Printf.printf "%i | %s | %s | %s\n"
                   a.Cpdfattach.pagenumber
                   a.Cpdfattach.name
                   (match a.Cpdfattach.description with None -> "" | Some s -> "\"" ^ s ^ "\"")
                   (match a.Cpdfattach.relationship with None -> "" | Some s -> s))
              attachments;
          end
  | DumpAttachedFiles ->
      let pdf = get_single_pdf args.op false in
        begin match args.out with
        | NoOutputSpecified -> Cpdfattach.dump_attached_files pdf ""
        | File n -> Cpdfattach.dump_attached_files pdf n
        | Stdout -> error "Can't dump attachments to stdout"
        end
  | RemoveAttachedFiles ->
      write_pdf false (Cpdfattach.remove_attached_files (get_single_pdf args.op false))
  | AttachFile attachments ->
      begin match args.inputs with
      | [(k, _, _, _, _, _) as input] ->
          let pdf = get_pdf_from_input_kind input args.op k in
            let topage =
              match args.topage with
              | None -> None
              | Some s -> Some (parse_single_page "-to-page" pdf s)
            in
            let pdf = fold_left (fun pdf a -> Cpdfattach.attach_file args.keepversion topage pdf a.orelationship a.odescription a.ofilename) pdf (rev attachments) in
              write_pdf false pdf
      | _ -> error "attach file: No input file specified"
      end
  | AddAttachedFilesJSON f ->
      let pdf = get_single_pdf args.op false in
      let attachments =
        match Cpdfyojson.Safe.from_file f with
         `List l ->
           let l = map (function `Assoc l -> `Assoc (sort compare l) | x -> x) l in
             map
               (function
                 | `Assoc [("Data", `String data); ("Description", desc); ("Name", `String name); ("Page", `Int n); ("Relationship", rel); ] ->
                    (begin match n with 0 -> None | n -> Some n end,
                     Pdftext.pdfdocstring_of_utf8 name,
                     begin match desc with `Null -> None | `String s -> Some s | _ -> error "JSON: bad description" end,
                     begin match rel with `Null -> None | `String s -> Some s | _ -> error "JSON: bad relationship" end,
                     bytes_of_string data)
                 | _ -> error "JSON: bad attachment")
               l
        | _ -> error "JSON: top-level list expected."
      in
        let pdf = fold_left (fun pdf (p, n, d, r, data) -> Cpdfattach.attach_file ?memory:(Some data) args.keepversion p pdf r d n) pdf attachments in
          write_pdf false pdf
  | PadBefore ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          let padwith =
            match args.padwith with
              None -> None
            | Some filename -> Some (read_secondary_pdf filename)
          in
            write_pdf false (Cpdfpad.padbefore ?padwith range pdf)
  | PadAfter ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          let padwith =
            match args.padwith with
              None -> None
            | Some filename -> Some (read_secondary_pdf filename)
          in
            write_pdf false (Cpdfpad.padafter ?padwith range pdf)
  | PadEvery n ->
      let pdf = get_single_pdf args.op false in
        let range =
          match keep (function m -> m mod n = 0) (ilist 1 (Pdfpage.endpage pdf)) with
          | [] -> []
          | l -> if last l = Pdfpage.endpage pdf then all_but_last l else l
        in
          let padwith =
            match args.padwith with
              None -> None
            | Some filename -> Some (read_secondary_pdf filename)
          in
            write_pdf false (Cpdfpad.padafter ?padwith range pdf)
  | PadMultiple n ->
      let pdf = get_single_pdf args.op false in
        write_pdf false (Cpdfpad.padmultiple n pdf)
  | PadMultipleBefore n ->
      let pdf = get_single_pdf args.op false in
        write_pdf false (Cpdfpad.padmultiple (-n) pdf)
  | Draft ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdfdraft.draft args.removeonly args.boxes range pdf)
  | AddText text ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          let cpdffont = Cpdfdrawcontrol.embed_font () in
            warn_prerotate range pdf;
            let pdf =
              if args.prerotate then prerotate range pdf else pdf
            and filename =
              match args.inputs with
              | (InFile inname, _, _, _, _, _)::_ -> inname
              | _ -> ""
            in
              write_pdf false
                (Cpdfaddtext.addtexts
                   args.linewidth args.outline args.fast !Cpdfdrawcontrol.fontname
                   cpdffont args.bates args.batespad args.color args.position
                   args.linespacing !Cpdfdrawcontrol.fontsize args.underneath text range
                   args.relative_to_box args.opacity
                   args.justification args.midline args.topline args.text_rotation filename
                   args.coord ~raw:args.raw args.url_border pdf)
  | RemoveText ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdfremovetext.removetext range pdf)
  | AddRectangle ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false
            (Cpdfaddtext.addrectangle
               args.fast args.coord
               args.color args.outline args.linewidth args.opacity args.position
               args.relative_to_box args.underneath range pdf)
  | AddBookmarks file ->
      write_pdf false
        (Cpdfbookmarks.add_bookmarks ~json:args.format_json true (Pdfio.input_of_channel (open_in_bin file))
          (get_single_pdf args.op false))
  | RemoveBookmarks ->
      write_pdf false (Pdfmarks.remove_bookmarks (get_single_pdf args.op false))
  | TwoUp ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfimpose.twoup ~process_struct_tree:args.process_struct_trees args.fast pdf range)
  | TwoUpStack ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfimpose.twoup_stack ~process_struct_tree:args.process_struct_trees args.fast pdf range)
  | Impose fit ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let x, y = Cpdfcoord.parse_coordinate pdf args.coord in
        if not fit && (x < 0.0 || y < 0.0) then error "Negative imposition parameters not allowed." else
        write_pdf false
          (Cpdfimpose.impose ~process_struct_tree:args.process_struct_trees ~x ~y ~fit ~columns:args.impose_columns ~rtl:args.impose_rtl ~btt:args.impose_btt ~center:args.impose_center
                      ~margin:args.impose_margin ~spacing:args.impose_spacing ~linewidth:args.impose_linewidth ~fast:args.fast pdf range)
  | StampOn over ->
      let overpdf =
        match over with
        | "stamp_use_stdin" -> pdf_of_stdin "" ""
        | x -> read_secondary_pdf x
      in
        let pdf = get_single_pdf args.op false in
          let range = parse_pagespec pdf (get_pagespec ()) in
            warn_prerotate range pdf;
            warn_prerotate [1] overpdf;
            let pdf = if args.prerotate then prerotate range pdf else pdf in
            let overpdf = if args.prerotate then prerotate [1] overpdf else overpdf in
            let pdf =
              Cpdfpage.stamp
                ~process_struct_tree:args.process_struct_trees args.relative_to_box args.position args.topline args.midline args.fast
                args.scale_stamp_to_fit true range overpdf pdf
            in
              write_pdf false pdf
  | StampUnder under ->
      let underpdf =
        match under with
        | "stamp_use_stdin" -> pdf_of_stdin "" ""
        | x -> read_secondary_pdf x
      in
        let pdf = get_single_pdf args.op false in
          let range = parse_pagespec pdf (get_pagespec ()) in
            warn_prerotate range pdf;
            warn_prerotate [1] underpdf;
            let pdf = if args.prerotate then prerotate range pdf else pdf in
            let underpdf = if args.prerotate then prerotate [1] underpdf else underpdf in
            let pdf =
              Cpdfpage.stamp
                ~process_struct_tree:args.process_struct_trees args.relative_to_box args.position args.topline args.midline args.fast
                args.scale_stamp_to_fit false range underpdf pdf
            in
              write_pdf false pdf
  | CombinePages over ->
      let underpdf = get_single_pdf args.op false in
      let overpdf = read_secondary_pdf over in
        warn_prerotate (parse_pagespec underpdf "all") underpdf;
        warn_prerotate (parse_pagespec overpdf "all") overpdf;
        let combined =
          Cpdfpage.combine_pages
            ~process_struct_tree:args.process_struct_trees
            args.fast
              (prerotate (parse_pagespec underpdf "all") underpdf)
              (prerotate (parse_pagespec overpdf "all") overpdf)
              args.scale_stamp_to_fit args.underneath
        in
          (* Only the under file is read with passwords, so it is the only one
          which may be encrypted. For -recrypt, the result is encrypted as it
          was. Combining has lost its encryption. *)
          Cpdfutil.copy_encryption ~from:underpdf combined;
          write_pdf false combined
  | Encrypt ->
      let pdf = get_single_pdf args.op false in
        let pdf = Cpdfsqueeze.recompress_pdf pdf
        and encryption = build_enc () in
          Pdf.remove_unreferenced pdf;
          if not args.keepversion then
            begin
              let newversion =
                match args.crypt_method with
                "40bit" -> 1 | "128bit" -> 4 | "AES" -> 6 | "AES256" | "AES256ISO" -> 7 | _ -> 0
              in
                let newversion = if args.create_objstm then 5 else newversion in
                  if pdf.Pdf.major = 1 then pdf.Pdf.minor <- max pdf.Pdf.minor newversion
            end;
            write_pdf ~encryption false pdf
  | Decrypt ->
      args.recrypt <- false;
      write_pdf false (get_single_pdf args.op false)
  | RemoveMetadata all ->
      write_pdf false ((if all then Cpdfmetadata.remove_all_metadata else Cpdfmetadata.remove_metadata) (get_single_pdf args.op false))
  | ExtractMetadata ->
      let output_spec =
        begin match args.out with
        | File output_spec -> output_spec
        | _ -> ""
        end
      in
        let pdf = get_single_pdf args.op true in
          Cpdfmetadata.extract_all_metadata pdf output_spec
  | ExtractImages ->
      let output_spec =
        begin match args.out with
        | File output_spec -> output_spec
        | _ -> ""
        end
      in
        let pdf = get_single_pdf args.op true in
          let range = parse_pagespec pdf (get_pagespec ()) in
            Cpdfimage.extract_images ~merge_masks:args.merge_masks ~inline:args.inline ~raw:args.raw ?path_to_p2p:(match args.path_to_p2p with "" -> None | x -> Some x) ?path_to_im:(match args.path_to_im with "" -> None | x -> Some x) args.dedup args.dedup_per_page pdf range output_spec
  | ExtractSingleImage objnum ->
      let output_spec =
        begin match args.out with
        | File output_spec -> output_spec
        | _ -> ""
        end
      in
        let pdf = get_single_pdf args.op true in
          Cpdfimage.extract_single_image ~merge_masks:args.merge_masks ~raw:args.raw ?path_to_p2p:(match args.path_to_p2p with "" -> None | x -> Some x) ?path_to_im:(match args.path_to_im with "" -> None | x -> Some x) pdf objnum output_spec
  | ImageResolution f ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
        if args.format_json then
          flprint (Pdfio.string_of_bytes (Cpdfimage.image_resolution_json ~inline:args.inline pdf range f))
        else
          let images = Cpdfimage.image_resolution ~inline:args.inline pdf range f in
            iter
              (function (pagenum, xobject, w, h, wdpi, hdpi, objnum) ->
                 Printf.printf "%i, %s, %i, %i, %f, %f, %i\n" pagenum xobject w h wdpi hdpi objnum)
               images
  | ListImages ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let json = Cpdfimage.images ~inline:args.inline pdf range in
        if args.format_json then
          flprint (Cpdfyojson.Safe.pretty_to_string json)
        else
          begin match json with
          | `List l ->
              iter
                (function (`Assoc [(_, `Int i);
                                   (_, `List pages);
                                   (_, `String name);
                                   (_, `Int w); (_, `Int h);
                                   (_, `Int size);
                                   (_, bpc); (_, cs); (_, filter);
                                   (_, `String masktype); (_, maskobjnum)]) ->
                   let pages = combine_with_spaces (map (function `Int i -> string_of_int i | _ -> "") pages) in
                   let filter = match filter with `String s -> s | _ -> "none" in
                   let bpc = match bpc with `Int bpc -> string_of_int bpc | _ -> "none" in
                   let cs = match cs with `String cs -> cs | _ -> "none" in
                   let maskobjnum = match maskobjnum with `Int n -> string_of_int n | _ -> "none" in
                     flprint (Printf.sprintf "%i, %s, %s, %i, %i, %i, %s, %s, %s, %s, %s\n" i pages name w h size bpc cs filter masktype maskobjnum)
                 | _ -> ())
                l
          | _ -> ()
          end
  | MissingFonts ->
      let pdf = get_single_pdf args.op true in
        let range = parse_pagespec pdf (get_pagespec ()) in
          Cpdffont.missing_fonts pdf range
  | AddPageLabels ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
        let prefix =
          match args.labelprefix with
          | None -> None
          | Some p -> Some (Pdftext.pdfdocstring_of_utf8 p)
        in
          Cpdfpagelabels.add_page_labels
            pdf args.labelsprogress args.labelstyle prefix args.labelstartval range;
          write_pdf false pdf
  | AddPageLabelsJSON f ->
      let pdf = get_single_pdf args.op false in
        Cpdfpagelabels.add_page_labels_json pdf (Cpdfyojson.Safe.from_file f);
        write_pdf false pdf
  | RemovePageLabels ->
      let pdf = get_single_pdf args.op false in
        Pdfpagelabels.remove pdf;
        write_pdf false pdf
  | PrintPageLabels ->
      let string_of_pagelabel l =
        (Printf.sprintf "labelstyle: %s\n" (Pdfpagelabels.string_of_labelstyle l.Pdfpagelabels.labelstyle)) ^
        (Printf.sprintf "labelprefix: %s\n"
           (match l.Pdfpagelabels.labelprefix with None -> "None" | Some s -> (Pdftext.utf8_of_pdfdocstring s))) ^
        (Printf.sprintf "startpage: %i\n" l.Pdfpagelabels.startpage) ^
        (Printf.sprintf "startvalue: %s\n" (string_of_int l.Pdfpagelabels.startvalue))
      in
        let pdf = get_single_pdf args.op true in
          if args.format_json then
            let json_of_pagelabel l =
              `Assoc
                [("labelstyle", `String (Pdfpagelabels.string_of_labelstyle l.Pdfpagelabels.labelstyle));
                 ("labelprefix", begin match l.Pdfpagelabels.labelprefix with None -> `Null | Some s -> `String (Pdftext.utf8_of_pdfdocstring s) end);
                 ("startpage", `Int l.Pdfpagelabels.startpage);
                 ("startvalue", `Int l.Pdfpagelabels.startvalue)]
            in
              flprint (Cpdfyojson.Safe.pretty_to_string (`List (map json_of_pagelabel (Pdfpagelabels.read pdf))))
          else
            iter
              print_string
              (map string_of_pagelabel (Pdfpagelabels.read pdf))
  | RemoveDictEntry key ->
      let pdf = get_single_pdf args.op true in
        Cpdfutil.remove_dict_entry pdf key args.dict_entry_search;
        write_pdf false pdf
  | ReplaceDictEntry key ->
      let pdf = get_single_pdf args.op true in
        Cpdfutil.replace_dict_entry pdf key args.replace_dict_entry_value args.dict_entry_search;
        write_pdf false pdf
  | PrintDictEntry key ->
      let pdf = get_single_pdf args.op true in
        if args.format_json then
          print_string (Pdfio.string_of_bytes (Cpdftweak.get_dict_entries ~utf8:true pdf key))
        else
          Cpdftweak.print_dict_entry ~utf8:true pdf key
  | ListSpotColours ->
      let pdf = get_single_pdf args.op false in
        Cpdfspot.list_spot_colours pdf
  | RemoveSpotColour name ->
      if name = "" || name.[0] <> '/' then error "-remove-spot-color: name must begin with /";
        begin match name with
        | "/All" | "/None" | "/Cyan" | "/Magenta" | "/Yellow" | "/Black" ->
            error (Printf.sprintf "-remove-spot-color: %s is not a spot color" name)
        | _ -> ()
        end;
        let pdf = get_single_pdf args.op false in
          if not (Cpdfspot.remove_spot_colour pdf name) then
            Pdfe.log (Printf.sprintf "Warning: spot color %s not found\n" name);
          write_pdf false pdf
  | RemoveClipping ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdftweak.remove_clipping pdf range)
  | JoinContentStreams ->
      let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          write_pdf false (Cpdftweak.join_content_streams pdf range)
  | CreateMetadata ->
      let pdf = get_single_pdf args.op false in
        write_pdf false (Cpdfmetadata.create_metadata ~keepversion:args.keepversion pdf)
  | EmbedMissingFonts ->
      let fi =
        match args.inputs with
          [(InFile fi, _, _, _, _, _)] -> fi
        | _ -> error "Input method not supported for -embed-missing-fonts. Must be from file."
      in
      let fo =
        match args.out with
          File fo -> fo
        | _ -> error "Output method not supported for -embed-missing-fonts. Must be to file."
      in
        Cpdffont.embed_missing_fonts args.path_to_ghostscript args.gs_quiet fi fo
  | BookmarksOpenToLevel n ->
      let pdf = get_single_pdf args.op false in
        write_pdf false (Cpdfbookmarks.bookmarks_open_to_level n pdf)
  | CreatePDF ->
      let pdf =
        begin match args.subformat with
        | Some Cpdfua.PDFUA1 ->
            begin match args.title with None -> error "Provide -title" | _ -> () end;
            Cpdfua.create_pdfua1 (unopt args.title) args.createpdf_pagesize args.createpdf_pages
        | Some Cpdfua.PDFUA2 ->
            begin match args.title with None -> error "Provide -title" | _ -> () end;
            Cpdfua.create_pdfua2 (unopt args.title) args.createpdf_pagesize args.createpdf_pages
        | None ->
            Cpdfcreate.blank_document_paper args.createpdf_pagesize args.createpdf_pages
        end
      in
        args.create_objstm <- true;
        (* To allow cpdf a.pdf AND -create-pdf -o out.pdf i.e put -create-pdf anywhere. *)
        args.op <- None;
        args.inputs <- args.inputs @ [(AlreadyInMemory (pdf, "CreatePDF"), "all", "", "", ref false, None)];
        go ()
  | RemoveAllText ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfremovetext.remove_all_text ~only_invisible:args.only_invisible range pdf)
  | ShowBoxes ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfpage.show_boxes pdf range)
  | TrimMarks ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfpage.trim_marks pdf range)
  | Postpend s | Prepend s as x ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let before = match x with Prepend _ -> true | _ -> false in
        write_pdf false (Cpdftweak.append_page_content s before args.fast range pdf)
  | OutputJSON ->
      let pdf = get_single_pdf args.op false in
        write_json args.out pdf
  | OCGCoalesce ->
      let pdf = get_single_pdf args.op false in
        Cpdfocg.ocg_coalesce pdf;
        write_pdf false pdf
  | OCGList ->
      let pdf = get_single_pdf args.op true in
        Cpdfocg.ocg_list args.format_json pdf
  | OCGReplace json ->
      let pdf = get_single_pdf args.op false in
        Cpdfocg.ocg_replace json pdf;
        write_pdf false pdf
  | OCGRename ->
      let pdf = get_single_pdf args.op false in
        Cpdfocg.ocg_rename args.ocgrenamefrom args.ocgrenameto pdf;
        write_pdf false pdf
  | OCGOrderAll ->
      let pdf = get_single_pdf args.op false in
        Cpdfocg.ocg_order_all pdf;
        write_pdf false pdf
  | OCGRemove ->
      let pdf = get_single_pdf args.op false in
        Cpdfocg.ocg_remove pdf;
        write_pdf false pdf
  | StampAsXObject stamp ->
      let stamp_pdf =
        match stamp with
        | "stamp_use_stdin" -> pdf_of_stdin "" ""
        | x -> read_secondary_pdf x
      in
        let pdf = get_single_pdf args.op false in
        let range = parse_pagespec pdf (get_pagespec ()) in
          let pdf, xobj_name =
            Cpdfxobject.stamp_as_xobject pdf range stamp_pdf
          in
            Printf.printf "%s\n" xobj_name;
            flush stdout;
            write_pdf false pdf
  | PrintFontEncoding fontname ->
      let pdf = get_single_pdf args.op true in
        Cpdffont.print_font_table pdf fontname args.copyfontpage
  | TableOfContents ->
      let pdf = get_single_pdf args.op false in
      let cpdffont = Cpdfdrawcontrol.embed_font () in
      let pdf =
        Cpdftoc.typeset_table_of_contents
          ~font:cpdffont ~fontsize:!Cpdfdrawcontrol.fontsize ~title:args.toc_title
          ~bookmark:args.toc_bookmark ~dotleader:args.dot_leader ~process_struct_tree:args.process_struct_trees ?subformat:args.subformat pdf
      in
        write_pdf false pdf
  | Typeset filename ->
      let text = Pdfio.bytes_of_input_channel (open_in_bin filename) in
      let cpdffont = Cpdfdrawcontrol.embed_font () in
      let pdf =
        Cpdftexttopdf.typeset
          ~process_struct_tree:args.process_struct_trees ?subformat:args.subformat ?title:args.title ?margin:args.margin ~font:cpdffont ~papersize:args.createpdf_pagesize
          ~fontsize:!Cpdfdrawcontrol.fontsize ~colour:args.color ~opacity:args.opacity ~linespacing:args.linespacing ~linewidth:args.linewidth ~outline:args.outline text
      in
        write_pdf false pdf
  | TextWidth s ->
      let rawwidth =
        match Cpdfdrawcontrol.embed_font () with
        | Cpdfembed.ExistingNamedFont ->
            if args.inputs = [] then error "-text-width: to use a font from a PDF, an input file must be given";
            let pdf = get_single_pdf args.op true in
            let page = List.nth (Pdfpage.pages_of_pagetree pdf) (hd (parse_pagespec pdf (get_pagespec ())) - 1) in
              Cpdfaddtext.text_width_of_named_font pdf page !Cpdfdrawcontrol.fontname s
        | font -> Cpdfembed.text_width_of_cpdffont font s
      in
        Printf.printf "%f\n" ((rawwidth *. !Cpdfdrawcontrol.fontsize) /. 1000.)
  | Draw ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let ops = match !Cpdfdrawcontrol.drawops with [("_MAIN", ops)] -> rev ops | _ -> error "not enough -end-xobj or -et" in
        write_pdf
          false
          (Cpdfdraw.draw ~struct_tree:args.draw_struct_tree ~fast:args.fast ~underneath:args.underneath ~filename:args.original_filename ~bates:args.bates ~batespad:args.batespad range pdf ops)
  | Composition json ->
      let pdf = get_single_pdf args.op false in
      let filesize =
        match args.inputs with
        | (InFile inname, _, _, _, _, _)::_ -> filesize inname
        | _ -> 0
      in
        Cpdfcomposition.show_composition filesize json pdf
  | Chop (x, y) ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfchop.chop ~x ~y ~columns:args.impose_columns ~btt:args.impose_btt ~rtl:args.impose_rtl pdf range)
  | ChopHV (is_h, line) ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfchop.chop_hv ~is_h ~line ~columns:args.impose_columns pdf range)
  | ProcessImages ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        Cpdfimage.process
          ~force:args.process_images_force
          ~q:args.jpegquality ~qlossless:args.jpegqualitylossless ~qlossless2000:args.jpeg2000qualitylossless
          ~onebppmethod:args.onebppmethod ~jbig2_lossy_threshold:args.jbig2_lossy_threshold
          ~length_threshold:args.length_threshold ~percentage_threshold:args.percentage_threshold ~pixel_threshold:args.pixel_threshold 
          ~dpi_threshold:args.dpi_threshold ~factor:args.resample_factor ~interpolate:args.resample_interpolate
          ~jpeg_to_jpeg_scale:args.jpegtojpegscale ~jpeg_to_jpeg_dpi:args.jpegtojpegdpi
          ~path_to_jbig2dec:args.path_to_jbig2dec ~path_to_jbig2enc:args.path_to_jbig2enc ~path_to_convert:args.path_to_im range pdf;
        write_pdf false pdf
  | ExtractStream s ->
      let pdf = get_single_pdf args.op true in
        extract_stream pdf args.extract_stream_decompress s
  | ReplaceStream s ->
      let pdf = get_single_pdf args.op false in
        Cpdftweak.replace_stream pdf s args.replace_stream_with;
        write_pdf false pdf
  | PrintObj s ->
      let pdf = get_single_pdf args.op true in
        print_obj args.format_json pdf s
  | ReplaceObj (a, b) ->
      let pdf = get_single_pdf args.op false in
      let pdfobj = pdf_or_json b in
        Cpdftweak.replace_obj pdf a pdfobj;
        write_pdf false pdf
  | RemoveObj s ->
      let pdf = get_single_pdf args.op true in
        Cpdftweak.remove_obj pdf s;
        write_pdf false pdf
  | Verify standard ->
      begin match standard with
      | "PDF/UA-1(matterhorn)" ->
          let pdf = get_single_pdf args.op false in
          let testname = match args.verify_single with None -> "" | Some x -> x in
            if args.format_json
              then flprint (Cpdfyojson.Safe.pretty_to_string (Cpdfua.test_matterhorn_json pdf testname))
              else Cpdfua.test_matterhorn_print pdf testname
      | _ -> error "Unknown verification type."
      end
  | MarkAs standard ->
      begin match standard with
      | Cpdfua.PDFUA1 ->
          let pdf = get_single_pdf args.op false in
            Cpdfua.mark pdf;
            write_pdf false pdf
      | Cpdfua.PDFUA2 ->
          let pdf = get_single_pdf args.op false in
            Cpdfua.mark2 2024 pdf;
            write_pdf false pdf
      end
  | RemoveMark standard ->
      begin match standard with
      | Cpdfua.PDFUA1 | Cpdfua.PDFUA2 ->
          let pdf = get_single_pdf args.op false in
            Cpdfua.remove_mark pdf;
            write_pdf false pdf
      end
  | PrintStructTree ->
      let pdf = get_single_pdf args.op true in
        Cpdfua.print_struct_tree pdf
  | ExtractStructTree ->
      let pdf = get_single_pdf args.op true in
      let json = Cpdfua.extract_struct_tree pdf in
        json_to_output json args.out
  | ReplaceStructTree s ->
      let pdf = get_single_pdf args.op false in
      let json = Cpdfyojson.Safe.from_file s in
        Cpdfua.replace_struct_tree pdf json;
        write_pdf false pdf
  | RemoveStructTree ->
      let pdf = get_single_pdf args.op false in
      let pdf = Cpdfpage.remove_struct_tree pdf in
        write_pdf false pdf
  | MarkAsArtifact ->
      let pdf = get_single_pdf args.op false in
      let pdf = Cpdfpage.mark_all_as_artifact pdf in
        write_pdf false pdf
  | SetLanguage s ->
      let pdf = get_single_pdf args.op false in
        Cpdfmetadata.set_language pdf s;
        write_pdf false pdf
  | Redact ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let pdf = Cpdfredact.redact_whole_page ~struct_spec:args.redact_structure ~link_spec:args.redact_links ~bookmark_spec:args.redact_bookmarks pdf range in
      let pdf = if args.redact_sanitize then sanitize pdf else pdf in
        write_pdf false pdf
  | RedactShape rectspec ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let rects = Cpdfcoord.parse_rectangles pdf rectspec in
      let paths = map (fun (minx, miny, w, h) -> (minx, miny, minx +. w, miny +. h)) rects in
      let pdf =
        Cpdfredact.redact
          pdf ~text_spec:args.redact_text ~image_spec:args.redact_images ~inline_image_spec:args.redact_inline_images ~vector_spec:args.redact_vectors
          ~bookmark_spec:args.redact_bookmarks ~link_spec:args.redact_links ~annotation_spec:args.redact_annotations ~struct_spec:args.redact_structure
          ~path_to_jbig2dec:args.path_to_jbig2dec
          ~path_to_convert:args.path_to_im ~path_to_jbig2enc:args.path_to_jbig2enc ~paths ~invert:args.redact_invert ~show:args.redact_show ~color:args.color
          ~outline:args.outline ~opacity:args.opacity ~linewidth:args.linewidth ~underneath:args.underneath range
      in
      let pdf = if args.redact_sanitize then sanitize pdf else pdf in
        write_pdf false pdf
  | RedactApply ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let pdf =
        Cpdfredact.apply
          pdf ~appearance:args.redact_apply_appearance ~text_spec:args.redact_text ~image_spec:args.redact_images ~inline_image_spec:args.redact_inline_images
          ~vector_spec:args.redact_vectors ~annotation_spec:args.redact_annotations ~bookmark_spec:args.redact_bookmarks ~link_spec:args.redact_links
          ~struct_spec:args.redact_structure
          ~path_to_jbig2dec:args.path_to_jbig2dec ~path_to_convert:args.path_to_im ~path_to_jbig2enc:args.path_to_jbig2enc
          ~invert:args.redact_invert ~show:args.redact_show ~color:args.color ~outline:args.outline ~opacity:args.opacity ~linewidth:args.linewidth
          ~underneath:args.underneath range
      in
      let pdf = if args.redact_sanitize then sanitize pdf else pdf in
        write_pdf false pdf
  | RedactApplyType typ ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let pdf =
        Cpdfredact.apply
          pdf ~appearance:args.redact_apply_appearance ~text_spec:args.redact_text ~image_spec:args.redact_images ~inline_image_spec:args.redact_inline_images ~vector_spec:args.redact_vectors
          ~annotation_spec:args.redact_annotations ~bookmark_spec:args.redact_bookmarks ~link_spec:args.redact_links ~struct_spec:args.redact_structure ~path_to_jbig2dec:args.path_to_jbig2dec ~path_to_convert:args.path_to_im
          ~path_to_jbig2enc:args.path_to_jbig2enc ~typ ~invert:args.redact_invert ~show:args.redact_show ~color:args.color ~outline:args.outline ~opacity:args.opacity
          ~linewidth:args.linewidth ~underneath:args.underneath range
      in
      let pdf = if args.redact_sanitize then sanitize pdf else pdf in
        write_pdf false pdf
  | Rasterize ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        write_pdf false (Cpdfrasterize.rasterize tempfiles args.path_to_ghostscript args.gs_quiet args.rast_remake ?subformat:args.subformat ?title:args.title args.rast_antialias args.rast_downsample args.rast_device args.rast_res args.rast_annots args.rast_jpeg_quality pdf range)
  | OutputImage ->
      let spec = match args.out with File spec -> spec | _ -> error "Output must be to a file" in
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
        Cpdfrasterize.write_images tempfiles args.path_to_ghostscript args.gs_quiet args.rast_device args.rast_res args.rast_jpeg_quality args.tobox args.rast_annots args.rast_antialias args.rast_downsample spec pdf range
  | RemoveJavaScript ->
      let pdf = get_single_pdf args.op false in
        Cpdfjs.remove_javascript pdf;
        write_pdf false pdf
  | ContainsJavaScript ->
      let pdf = get_single_pdf args.op true in
        print_string (Printf.sprintf "%b\n" (Cpdfjs.contains_javascript pdf))
  | CheckTransparency ->
      let pdf = get_single_pdf args.op true in
        let range = parse_pagespec pdf (get_pagespec ()) in
          iter (Printf.printf "%i\n") (Cpdftransparency.pages_with_transparency pdf range)
  | Portfolio ->
      let pdf = get_single_pdf args.op true in
        args.create_objstm <- true;
        Cpdfportfolio.portfolio pdf (rev args.portfolio_files);
        write_pdf false pdf
  | RemoveArticleThreads ->
      let pdf = get_single_pdf args.op false in
        remove_article_threads pdf;
        write_pdf false pdf
  | RemovePagePiece ->
      let pdf = get_single_pdf args.op false in
        remove_page_piece pdf;
        write_pdf false pdf
  | RemoveSearchIndex ->
      let pdf = get_single_pdf args.op false in
        remove_search_index pdf;
        write_pdf false pdf
  | RemoveOutputIntents ->
      let pdf = get_single_pdf args.op false in
        remove_output_intents pdf;
        write_pdf false pdf
  | RemoveWebCapture ->
      let pdf = get_single_pdf args.op false in
        remove_web_capture pdf;
        write_pdf false pdf
  | RemoveProcsets ->
      let pdf = get_single_pdf args.op false in
        remove_procsets pdf;
        write_pdf false pdf
  | Summary ->
      let nohelp =
        [("-help", Arg.Unit (fun () -> ()), " Show help");
         ("--help", Arg.Unit (fun () -> ()), "");
         ("-summary", Arg.Unit (fun () -> ()), " Show this summary")]
      in
        flprint (implode (tl (explode ((Arg.usage_string (Arg.align (sort (fun (a, _, _) (b, _, _) -> compare a b) (nohelp @ specs))) "")))))
  | Revisions ->
      begin try ignore (get_single_pdf ~revisions:true args.op true) with
        Pdfread.Revisions n -> Printf.printf "%i\n" n
      end
  | SigInfo ->
      let pdf = get_single_pdf args.op true in
        show_digital_signature_info pdf args.format_json
  | RemoveStreamContent -> 
      let pdf = get_single_pdf args.op true in
        Pdf.objiter
          (fun i obj ->
             match obj with
             | Pdf.Stream ({contents = dict, stream} as s) -> s := (dict, Got (mkbytes 0))
             | x -> ())
          pdf;
        write_pdf false pdf
  | ShowBoundingBoxes shape ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let paths =
        match shape with
        | "" -> map (fun _ -> None) (ilist 1 (Pdfpage.endpage pdf))
        | rect ->
            let rects = Cpdfcoord.parse_rectangles pdf rect in
              map (fun (minx, miny, w, h) -> Some (minx, miny, minx +. w, miny +. h)) rects
      in
      let pdf = Cpdfredact.show_bounding_boxes ~fast:args.fast ~paths ~light:args.show_bboxes_light pdf range in
        write_pdf false pdf
  | RevealText ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let pdf = Cpdftweak.reveal_hidden_text range pdf in
        write_pdf false pdf
  | PageContentJSON ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
        let jsons =
          option_map2
            (fun page pnum ->
               Cpdfutil.progress_page pnum;
               let r =
                 if mem pnum range then
                   Some (`Assoc
                           [("page", `Int pnum);
                            ("contents", Cpdfcontent.to_json
                                           ~pdf
                                           ~mediabox:(Pdf.parse_rectangle pdf page.Pdfpage.mediabox)
                                           ~resources:page.Pdfpage.resources
                                           ~graphics:args.page_content_graphics
                                           ~text:args.page_content_text
                                           ~images:args.page_content_images
                                           (Pdfops.parse_operators pdf page.Pdfpage.resources page.Pdfpage.content))])
                 else
                   None
               in
                 Cpdfutil.progress_endpage ();
                 r)
            (Pdfpage.pages_of_pagetree pdf)
            (ilist 1 (Pdfpage.endpage pdf))
        in
          begin match args.out with
          | File outname ->
              write_output_channel outname
                (fun channel -> Cpdfyojson.Safe.pretty_to_channel channel (`List jsons))
          | Stdout -> Cpdfyojson.Safe.pretty_to_channel stdout (`List jsons)
          | _ -> error "Unknown output type"
          end;
          Cpdfutil.progress_done ()
  | TestExtractText ->
      (* Read the input before opening the output, which may be the same file. *)
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
        begin match args.out with
        | File outname ->
            write_output_channel outname
              (fun channel -> Cpdfcontent.test_extract_text pdf range channel)
        | Stdout -> Cpdfcontent.test_extract_text pdf range stdout
        | _ -> error "Unknown output type"
        end
  | AddAnnotation ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let x, y, w, h = Cpdfcoord.parse_rectangle pdf args.rectangle in
      let minx, miny, maxx, maxy = x, y, x +. w, y +. h in
      let pdf =
        Cpdfannot.add_annotation
          (minx, miny, maxx, maxy)
          ~fill_color:args.redaction_annotation_fill_color
          ~outline_color:args.redaction_annotation_outline_color
          ~applied_opacity:args.redaction_annotation_applied_opacity
          ~overlay:args.redact_overlay_text
          ~overlay_text_colour:args.redaction_annotation_text_color
          ~overlay_justification:args.justification
          ~overlay_repeat:args.redact_overlay_repeat
          ~overlay_auto_size:args.redact_overlay_auto_size
          ~font:(Cpdfdrawcontrol.embed_font ())
          ~fontsize:!Cpdfdrawcontrol.fontsize
          ~text_opacity:args.opacity
          ~linespacing:args.linespacing
          ~linewidth:args.linewidth
          ~outline:args.outline
          pdf range
      in
        write_pdf false pdf
  | RemoveMarkedContent ->
      let pdf = get_single_pdf args.op true in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let pdf = Cpdftweak.remove_marked_content pdf range in
        write_pdf false pdf
  | RemoveAcroForm ->
      let pdf = get_single_pdf args.op false in
        remove_acroform pdf;
        write_pdf false pdf
  | FlattenAnnotations ->
      let pdf = get_single_pdf args.op false in
      let range = parse_pagespec pdf (get_pagespec ()) in
      let pdf = Cpdfannot.flatten ~subtypes:args.annotation_subtypes ~subtypes_no:args.annotation_no_subtypes pdf range in
        write_pdf false pdf
  | Sanitize ->
      let pdf = get_single_pdf args.op false in
      let pdf = sanitize pdf in
        write_pdf false pdf
  | RemovePageComments ->
      let pdf = get_single_pdf args.op false in
      let pdf = Cpdftweak.remove_page_comments pdf in
        write_pdf false pdf
  | RemoveThumbnails ->
      let pdf = get_single_pdf args.op false in
        Cpdfutil.remove_dict_entry pdf "/Thumb" None;
        write_pdf false pdf

(* Advise the user if a combination of command line flags makes little sense,
or error out if it make no sense at all. *)
let check_command_line () =
  if args.gs_malformed && !Pdfread.error_on_malformed then
    error "Setting both -gs-malformed and -error-on-malformed makes no sense"

let parse_argv () s specs anon_fun usage_msg =
  if args.debug then
    Array.iter (fun s -> Pdfe.log (Printf.sprintf "arg: %s\n" s)) Sys.argv;
  Arg.parse_argv ~current:(ref 0) s specs anon_fun usage_msg;
  check_command_line ()

(* The old -control mechanism clashed with AND, but must be retained for
backwards compatibility. There is a new mechanism -args file which performs
direct textual substitution of the file, before any expansion of ANDs *)
let rec expand_args_inner prev = function
    [] -> rev prev
  | "-args"::filename::r ->
      let parsed =
        parse_chars [] (charlist_of_bytes (Pdfio.bytes_of_input_channel (open_in_bin filename)))
      in
        expand_args_inner (rev parsed @ prev) r
  | "-args-json"::filename::r ->
      let parsed =
        try
          match Cpdfyojson.Safe.from_file filename with
          | `List ls -> map (function `String s -> s | _ -> raise Exit) ls
          | _ -> raise Exit
        with
          Exit -> error "Syntax error in JSON control file."
      in
        expand_args_inner (rev parsed @ prev) r
  | h::t -> expand_args_inner (h::prev) t

let expand_args argv =
  let l = Array.to_list argv in
    Array.of_list (expand_args_inner [] l)

let gs_malformed_force fi fo =
  Cpdfutil.check_injectible fi;
  Cpdfutil.check_injectible fo;
  if args.path_to_ghostscript = "" then begin
    Pdfe.log "Please supply path to gs with -gs\n";
    exit 2
  end;
    let gscall =
      Filename.quote_command args.path_to_ghostscript
        ((if args.gs_quiet then ["-dQUIET"] else []) @
        ["-dNOPAUSE"; "-sDEVICE=pdfwrite"; "-sOUTPUTFILE=" ^ fo; "-dBATCH"; fi])
    in
      match Sys.command gscall with
      | 0 -> exit 0
      | _ -> Pdfe.log "Failed to mend file.\n"; exit 2

let process_env_vars () =
  match Sys.getenv_opt "CPDF_DEBUG" with
  | Some "true" -> args.debug <- true
  | Some "false" -> args.debug <- false
  | _ -> ()

(* Main function. *)
let go_withargv argv =
  (* Check for the standalone -gs-malformed-force special command line. This
   * has exactly one file input and exactly one output and just -gs <gs>
   * -gs-malformed-force between.  *)
  match argv with
  | [|_|] -> print_version ()
  | [|_; inputfilename; "-gs"; gslocation; "-gs-malformed-force"; "-o"; outputfilename|] ->
    Cpdfutil.check_injectible gslocation;
    args.path_to_ghostscript <- gslocation;
    ignore (gs_malformed_force inputfilename outputfilename);
    exit 0
  | [|_; inputfilename; "-gs"; gslocation; "-gs-malformed-force"; "-o"; outputfilename; "-gs-quiet"|] ->
    Cpdfutil.check_injectible gslocation;
    args.path_to_ghostscript <- gslocation;
    args.gs_quiet <- true;
    ignore (gs_malformed_force inputfilename outputfilename);
    exit 0
  | _ -> 
  Hashtbl.clear filenames;
  ops_in_chain := [];
  try
    (* Pre-expand -args *)
    let argv = expand_args argv in
    (* Split the arguments into sets either side of ANDs *)
    let sets =
      let args =
        (map (fun l -> "cpdf"::l) (split_around (eq "AND") (tl (Array.to_list argv))))
      in
        match args with
        | [] -> []
        | _ -> combine (map Array.of_list args) (map (eq (length args)) (ilist 1 (length args)))
    in
      iter
        (fun (s, islast) ->
           (*Printf.printf "AND:%b, %s\n" islast (Array.fold_left (fun x y -> x  ^ " " ^ y) "" s);
           flprint "\n";*)
           reset_arguments ();
           Cpdfdrawcontrol.drawops := [("_MAIN", [])];
           process_env_vars ();
           let addrange pdf = AlreadyInMemory (pdf, "fromAND"), args.dashrange, "", "", ref false, None in
             args.inputs <- rev (map addrange !output_pdfs) @ rev args.inputs;
             parse_argv () s (Arg.align specs) anon_fun usage_msg;
             args.inputs <- rev args.inputs;
             output_pdfs := [];
             check_raw ();
             go ())
         sets;
      flush stdout; (*r for Windows *)
      exit 0
  with
  | Arg.Bad s ->
      Pdfe.log
        (implode (takewhile (neq '\n') (explode s)) ^ " Use -help for help.\n\n");
      if not !stay_on_error then exit 2 else raise StayOnError
  | Arg.Help _ ->
      Arg.usage empty_specs usage_msg;
      flush stderr (*r for Windows *)
  | Sys_error s as e ->
      Pdfe.log (s ^ "\n\n");
      if not !stay_on_error then
        (if args.debug then raise e else exit 2)
      else raise StayOnError
  | Pdf.PDFError s as e ->
      Pdfe.log
        ("cpdf encountered an error. Technical details follow:\n\n" ^ s ^ "\n\n");
      if not !stay_on_error then
        if args.debug then raise e else exit 2
      else
        raise StayOnError
  | Cpdferror.SoftError s -> soft_error s
  | Cpdferror.HardError s -> error s
  | e ->
      Pdfe.log
        ("cpdf encountered an unexpected error. Technical Details follow:\n" ^
         Printexc.to_string e ^ "\n\n");
      if not !stay_on_error then
        (if args.debug then raise e else exit 2) else raise StayOnError

let go () =
  go_withargv Sys.argv
