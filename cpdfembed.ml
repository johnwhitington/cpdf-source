(* Embed a font *)
open Pdfutil

type t = Pdftext.font list * (int, int * int) Hashtbl.t (* Table returns font number and charcode for given unicode codepoint *)

type cpdffont =
  PreMadeFontPack of t
| EmbedInfo of {fontfile : Pdfio.bytes; fontname : string; encoding : Pdftext.encoding}
| ExistingNamedFont

let fontpack_of_standardfont sf =
  let te = Pdftext.text_extractor_of_font_real sf in
  let table = null_hash () in
  for x = 0 to 255 do
    let u = hd (Pdftext.codepoints_of_text te (string_of_char (char_of_int x))) in
      Hashtbl.add table u (0, x)
  done;
  ([sf], table)

let get_char (fonts, table) u =
  match Hashtbl.find table u with
  | (n, charcode) -> Some (charcode, n, List.nth fonts n)
  | exception Not_found -> None

let fontnum = ref 0

let basename () =
  incr fontnum;
  "AAAAA" ^ string_of_char (char_of_int (!fontnum + 65))

let make_single_font ~fontname ~encoding pdf f = 
  let name_1 = basename () in
  let module TT = Cpdftruetype in
  let fontfile =
    let len = Pdfio.bytes_size f.TT.subset_fontfile in
    Pdf.Stream
      {contents =
         (Pdf.Dictionary
            [("/Length", Pdf.Integer len); ("/Length1", Pdf.Integer len)],
          Pdf.Got f.TT.subset_fontfile)}
  in
  let fontfile_num = Pdf.addobj pdf fontfile in
  let open Pdftext in
  let fontmetrics =
    let a = Array.make 256 0. in
      for x = f.TT.firstchar to f.TT.lastchar do
        a.(x) <- float_of_int (f.TT.widths.(x - f.TT.firstchar))
      done;
      a
  in
  (f.TT.subset,
   SimpleFont
    {fonttype = Truetype;
     basefont = Printf.sprintf "/%s+%s" name_1 fontname;
     fontmetrics = Some fontmetrics;
     firstchar = f.TT.firstchar;
     lastchar = f.TT.lastchar;
     widths = f.TT.widths;
     fontdescriptor = Some
       {ascent = float_of_int f.TT.ascent;
        descent = float_of_int f.TT.descent;
        avgwidth = float_of_int f.TT.avgwidth;
        maxwidth = float_of_int f.TT.maxwidth;
        flags = f.TT.flags;
        italicangle = float_of_int f.TT.italicangle;
        capheight = float_of_int f.TT.capheight;
        xheight = float_of_int f.TT.xheight;
        stemv = float_of_int f.TT.stemv;
        fontbbox = (float_of_int f.TT.minx, float_of_int f.TT.miny,
                    float_of_int f.TT.maxx, float_of_int f.TT.maxy);
        fontfile = Some (FontFile2 fontfile_num);
        charset = None;
        tounicode = f.TT.tounicode};
     encoding})

let make_fontpack_hashtable fs =
  let indexes = indx0 fs in
  let table = null_hash () in
  iter2
    (fun i (subset, f) ->
      let charcode_extractor = Pdftext.charcode_extractor_of_font_real f in
        iter
          (fun u ->
            match charcode_extractor u with
            | Some x -> Hashtbl.add table u (i, x)
            | None -> Printf.printf "charcode_extractor could not find char U+%04x in make_fontpack_hashtable\n" u)
          subset)
    indexes fs;
  table

let rec collate_runs cfn a = function
  | [] -> rev (map rev a)
  | (charcode, fontnum, font) as h::t ->
      match a with
      | [] -> collate_runs fontnum [[h]] t
      | this::rest ->
          if fontnum = cfn
            then collate_runs cfn ((h::this)::rest) t
            else collate_runs fontnum ([h]::this::rest) t

let collate_runs = function
  | [] -> []
  | (_, fontnum, _)::_ as l -> collate_runs fontnum [] l

let fontnames =
  [(Pdftext.TimesRoman, ["NimbusRoman-Regular.ttf"]);
   (Pdftext.TimesBold, ["NimbusRoman-Bold.ttf"]);
   (Pdftext.TimesItalic, ["NimbusRoman-Italic.ttf"]);
   (Pdftext.TimesBoldItalic, ["NimbusRoman-BoldItalic.ttf"]);
   (Pdftext.Helvetica, ["NimbusSans-Regular.ttf"]);
   (Pdftext.HelveticaBold, ["NimbusSans-Bold.ttf"]);
   (Pdftext.HelveticaOblique, ["NimbusSans-Italic.ttf"]);
   (Pdftext.HelveticaBoldOblique, ["NimbusSans-BoldItalic.ttf"]);
   (Pdftext.Courier, ["NimbusMonoPS-Regular.ttf"]);
   (Pdftext.CourierBold, ["NimbusMonoPS-Bold.ttf"]);
   (Pdftext.CourierOblique, ["NimbusMonoPS-Italic.ttf"]);
   (Pdftext.CourierBoldOblique, ["NimbusMonoPS-BoldItalic.ttf"]);
   (Pdftext.Symbol, ["StandardSymbolsPS.ttf"]);
   (Pdftext.ZapfDingbats, ["D050000L.ttf"])]

let load_substitute dirname f =
  let filename = hd (List.assoc f fontnames) in
    (Pdfio.bytes_of_string (contents_of_file (Filename.concat dirname filename)),
     Filename.remove_extension filename)

(* Kerning. TrueType fonts are kerned from the data in the font file. The standard
   14 fonts are kerned from their AFM data. So are the fonts which -embed-std14
   substitutes for them, so that embedding does not alter the spacing. A substitute
   is recognised by its name. *)
let standard_font_of_font = function
  | Pdftext.StandardFont (sf, _) -> Some sf
  | Pdftext.SimpleFont {basefont} ->
      let name =
        match String.index_opt basefont '+' with
        | Some i -> String.sub basefont (i + 1) (String.length basefont - i - 1)
        | None -> basefont
      in
        List.find_map
          (fun (sf, files) -> if mem (name ^ ".ttf") files then Some sf else None)
          fontnames
  | _ -> None

(* Cleared by -no-kern. *)
let do_kern = ref true

(* Kerning for a font, with a function from charcodes to what is to be kerned. *)
type kerning =
  | Standard of Pdftext.standard_font * (int -> string option) (* Glyph names *)
  | TrueType of (int -> int -> int) * (int -> int option) (* Unicode codepoints *)
  | NoKerning

(* Kerning for each font, compared physically, and forgotten when the font is. *)
module Kernings =
  Ephemeron.K1.Make
    (struct type t = Pdftext.font let equal = ( == ) let hash = Hashtbl.hash end)

let kernings = Kernings.create 16

(* Subset fonts have arbitrary charcodes, so we go via unicode. *)
let add_truetype_kerning font kern codepoint_of_charcode =
  Kernings.replace kernings font
    (match standard_font_of_font font with
     | Some sf ->
         let names = Pdfglyphlist.reverse_glyph_hashes () in
           Standard (sf, fun c -> Option.bind (codepoint_of_charcode c) (fun u -> Hashtbl.find_opt names [u]))
     | None -> TrueType (kern, codepoint_of_charcode))

let kerning font =
  match Kernings.find_opt kernings font with
  | Some k -> k
  | None ->
      let k =
        match font with
        | Pdftext.StandardFont (sf, encoding) ->
            let encoding =
              match encoding with Pdftext.ImplicitInFontFile -> Pdftext.StandardEncoding | e -> e
            in
              Standard (sf, Hashtbl.find_opt (Pdftext.table_of_encoding encoding))
        | _ -> NoKerning
      in
        Kernings.replace kernings font k;
        k

(* The two characters may be in different subsets of the same font. *)
let kern (font, c) (font', c') =
  if not !do_kern then 0 else
  let apply kern a a' = match a, a' with Some x, Some x' -> kern x x' | _ -> 0 in
    match kerning font, kerning font' with
    | Standard (sf, name), Standard (sf', name') when sf = sf' ->
        apply (Pdfstandard14.glyph_kern sf) (name c) (name' c')
    | TrueType (kern, codepoint), TrueType (kern', codepoint') when kern == kern' ->
        apply kern (codepoint c) (codepoint' c')
    | _ -> 0

let embed_truetype pdf ~fontfile ~fontname ~codepoints ~encoding =
  if codepoints = [] then ([], null_hash ()) else (* Can't call Cpdftruetype.parse with empty codepoint set. *)
    (* The first subset, of characters in the encoding, can't be empty. So if the
       text is, for example, wholly Greek, add a space. *)
    let encoding_table = Pdftext.table_of_encoding encoding in
    let requested = codepoints in
    let codepoints =
      if List.exists (Hashtbl.mem encoding_table) codepoints then codepoints else int_of_char ' '::codepoints
    in
    let fs = Cpdftruetype.parse ~subset:codepoints fontfile encoding in
    (* Ignore control characters such as newlines, and any space we added. *)
    let missing =
      keep (fun u -> u >= 32 && mem u requested) (flatten (map (fun f -> f.Cpdftruetype.missing) fs))
    in
    if missing <> [] then
      Pdfe.log
        (Printf.sprintf "Warning: characters not found in font %s: %s\n"
          fontname (String.concat " " (map (Printf.sprintf "U+%04X") (sort compare (setify missing)))));
    let subsets_and_their_fonts = map (make_single_font ~fontname ~encoding pdf) fs in
    let fonts = map snd subsets_and_their_fonts in
    let table = make_fontpack_hashtable subsets_and_their_fonts in
      iter2
        (fun n (f, font) ->
          let codepoints = null_hash () in
            Hashtbl.iter (fun u (n', c) -> if n = n' then Hashtbl.replace codepoints c u) table;
            add_truetype_kerning font f.Cpdftruetype.kern (Hashtbl.find_opt codepoints))
        (indx0 fonts)
        (combine fs fonts);
      (fonts, table)

let rec total_kern = function
  | (c, _, f)::((c', _, f')::_ as t) -> kern (f, c) (f', c') + total_kern t
  | _ -> 0

let text_width fontpack s =
  let glyphs =
    option_map
      (fun u ->
        match get_char fontpack u with
        | None -> Pdfe.log (Printf.sprintf "Warning: character not found in font for unicode codepoint 0x%X\n" u); None
        | x -> x)
      (Pdftext.codepoints_of_utf8 s)
  in
  let width (c, _, font) =
    match font with
    | Pdftext.StandardFont (sf, encoding) ->
        float_of_int (Pdfstandard14.textwidth false encoding sf (string_of_char (char_of_int c)))
    | Pdftext.SimpleFont {fontmetrics = Some m} -> m.(c)
    | _ -> raise (Pdf.PDFError "Cpdfembed.text_width: unsupported font")
  in
    fsum (map width glyphs) +. float_of_int (total_kern glyphs)

let text_width_of_cpdffont font s =
  match font with
  | PreMadeFontPack fontpack -> text_width fontpack s
  | EmbedInfo {fontfile; fontname; encoding} ->
      let codepoints = setify (Pdftext.codepoints_of_utf8 s) in
        text_width (embed_truetype (Pdf.empty ()) ~fontfile ~fontname ~codepoints ~encoding) s
  | ExistingNamedFont ->
      raise (Pdf.PDFError "Cannot find the width of text in an existing named font without a PDF")

let show_text ?prev font s =
  let elts = ref [] in
  let start = ref 0 in
  let prev = ref prev in
    String.iteri
      (fun x c ->
         let this = (font, int_of_char c) in
         let k = match !prev with Some p -> kern p this | None -> 0 in
           if k <> 0 then
             begin
               (* A positive number in a TJ moves the next character to the left. *)
               elts := Pdf.Real (float_of_int ~-k)::Pdf.String (String.sub s !start (x - !start))::!elts;
               start := x
             end;
           prev := Some this)
      s;
    if !elts = [] then Pdfops.Op_Tj s else
      Pdfops.Op_TJ
        (Pdfops.tj_of_list (rev (Pdf.String (String.sub s !start (String.length s - !start))::!elts)))

let show_runs triples =
  let prev = ref None in
    option_map
      (function
       | [] -> None
       | (_, n, f)::_ as run ->
           let op = show_text ?prev:!prev f (implode (map (fun (c, _, _) -> char_of_int c) run)) in
           let c, _, _ = last run in
             prev := Some (f, c);
             Some (n, op))
      (collate_runs triples)
