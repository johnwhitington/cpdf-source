(* Make one or more subsets from a TrueType font *)
open Pdfutil
open Pdfio

let dbg =
  (* Pdfe.logger := (fun s -> print_string s; flush stdout) *)
  ref false

let test_subsetting = false

type t =
  {flags : int;
   minx : int;
   miny : int;
   maxx : int;
   maxy : int;
   italicangle : int;
   ascent : int;
   descent : int;
   capheight : int;
   stemv : int;
   xheight : int;
   avgwidth : int;
   maxwidth : int;
   firstchar : int;
   lastchar : int;
   widths : int array;
   subset_fontfile : Pdfio.bytes;
   subset : int list;
   tounicode : (int, string) Hashtbl.t option;
   kern : int -> int -> int;
   missing : int list}

let debug_t t =
  let hex u =
    let b = Buffer.create 32 in
    String.iter (fun x -> Buffer.add_string b (Printf.sprintf "%02X" (int_of_char x))) u;
    Buffer.contents b
  in
    Printf.printf "firstchar: %i\n" t.firstchar;
    Printf.printf "lastchar: %i\n" t.lastchar;
    Printf.printf "widths:"; Array.iter (Printf.printf " %i") t.widths; Printf.printf "\n";
    Printf.printf "fontfile of length %i\n" (bytes_size t.subset_fontfile);
    Printf.printf "subset:"; iter (Printf.printf " U+%04X") t.subset; Printf.printf "\n";
    Printf.printf "tounicode:\n";
    begin match t.tounicode with
    | None -> Printf.printf "None";
    | Some table ->
        iter
          (fun (k, v) -> Printf.printf "%i --> U+%s\n" k (hex v))
          (sort compare (list_of_hashtbl table))
    end;
    Printf.printf "\n"

let required_tables =
  ["head"; "hhea"; "loca"; "cmap"; "maxp"; "cvt "; "glyf"; "prep"; "hmtx"; "fpgm"]

let read_fixed b =
  let a = getval_31 b 16 in
  let b = getval_31 b 16 in
    a, b

let read_ushort b = getval_31 b 16

let read_ulong b = getval_32 b 32

let read_byte b = getval_31 b 8

let read_short b = sign_extend 16 (getval_31 b 16)

(*let read_f2dot14 b =
  let v = read_ushort b in
    float_of_int (sign_extend 2 (v lsr 14)) +. (float_of_int (v land 0x3FFF) /. 16384.)*)

let discard_bytes b n =
  for x = 1 to n do ignore (getval_31 b 8) done

let padding n =
  if n mod 4 = 0 then 0 else 4 - n mod 4

let padding32 n =
  i32ofi (padding (i32toi n))

let pdf_unit unitsPerEm x =
  int_of_float (Float.round (float_of_int x *. 1000. /. float_of_int unitsPerEm))

let string_of_tag t =
  Printf.sprintf "%c%c%c%c"
    (char_of_int (i32toi (Int32.shift_right t 24)))
    (char_of_int (i32toi (Int32.logand 0x000000FFl (Int32.shift_right t 16))))
    (char_of_int (i32toi (Int32.logand 0x000000FFl (Int32.shift_right t 8))))
    (char_of_int (i32toi (Int32.logand 0x000000FFl t)))

let read_format_6_encoding_table b =
  let firstCode = read_ushort b in
  let entryCount = read_ushort b in
  let t = null_hash () in
    for x = firstCode to firstCode + entryCount - 1 do
      Hashtbl.add t x (read_ushort b)
    done;
    t

let read_magic_formula b glyphIndexArrayStart seg segCount ro c sc =
  b.input.seek_in (glyphIndexArrayStart + (seg - segCount + ro / 2 + (c - sc)) * 2);
  b.bit <- 0;
  b.bitsread <- 0;
  b.currbyte <- 0;
  read_short b

let read_format_4_encoding_table b =
  let t = null_hash () in
  let segCountX2 = read_ushort b in
  let segCount = segCountX2 / 2 in
  let _ (* searchRange *) = read_ushort b in
  let _ (* entrySelector *) = read_ushort b in
  let _ (* rangeShift *) = read_ushort b in
  let endCodes = Array.init segCount (fun _ -> read_ushort b) in
  let _ (* reservedPad *) = read_ushort b in
  let startCodes = Array.init segCount (fun _ -> read_ushort b) in
  let idDelta = Array.init segCount (fun _ -> read_ushort b) in
  let idRangeOffset = Array.init segCount (fun _ -> read_ushort b) in
  let glyphIndexArrayStart = b.input.pos_in () in
    for seg = 0 to segCount - 1 do
      let ec, sc, del, ro = endCodes.(seg), startCodes.(seg), idDelta.(seg), idRangeOffset.(seg) in
        for c = sc to ec do
          if c != 0xFFFF then
            if ro = 0 then Hashtbl.add t c ((c + del) mod 65536) else
              let v = read_magic_formula b glyphIndexArrayStart seg segCount ro c sc in
                Hashtbl.add t c (((if v = 0 then c else v) + del) mod 65536)
        done
    done;
    t

(*let print_encoding_table fmt table =
  let unicodedata = Cpdfunicodedata.unicodedata () in
  let unicodetable = Hashtbl.create 16000 in
   iter
    (fun x ->
       Hashtbl.add unicodetable x.Cpdfunicodedata.code_value x.Cpdfunicodedata.character_name)
    unicodedata;
  let l = sort compare (list_of_hashtbl table) in
  if !dbg then Printf.printf "Format table %i: There are %i characters in this font\n" fmt (length l);
  iter
    (fun (c, gi) ->
      let str = Printf.sprintf "%04X" c in
        if !dbg then
          Printf.printf "Char %s (%s) is at glyph index %i\n"
          str (try Hashtbl.find unicodetable str with Not_found -> "Not_found") gi)
    l*)

let read_encoding_table fmt length version b =
  if !dbg then Printf.printf "********** format %i table has length, version %i, %i\n" fmt length version;
  match fmt with
  | 0 ->
      let t = null_hash () in
        for x = 0 to 255 do Hashtbl.add t x (read_byte b) done;
        t
  | 4 -> read_format_4_encoding_table b;
  | 6 -> read_format_6_encoding_table b;
  | n ->
      (*Pdfe.log (Printf.sprintf "read_encoding_table: format %i not known\n" n);*)
      null_hash ()

let read_loca_table indexToLocFormat numGlyphs b =
  match indexToLocFormat with
  | 0 -> Array.init (numGlyphs + 1) (function _ -> i32ofi (read_ushort b * 2))
  | 1 -> Array.init (numGlyphs + 1) (function _ -> read_ulong b)
  | _ -> raise (Pdf.PDFError "Unknown indexToLocFormat in read_loca_table")

let read_os2_table unitsPerEm b blength =
  let version = read_ushort b in
  if !dbg then Printf.printf "OS/2 table blength = %i bytes, version number = %i\n" blength version;
  let xAvgCharWidth = pdf_unit unitsPerEm (read_short b) in
  discard_bytes b 64; (* discard 14 entries usWeightClass...fsLastCharIndex *)
  (* -- end of original OS/2 Version 0 Truetype table. Must check length before reading now. *)
  let sTypoAscender = if blength > 68 then pdf_unit unitsPerEm (read_short b) else 0 in
  let sTypoDescender = if blength > 68 then pdf_unit unitsPerEm (read_short b) else 0 in
  discard_bytes b 6; (* discard sTypoLineGap...usWinDescent *)
  (* -- end of OpenType version 0 table *)
  discard_bytes b 8; (* discard ulCodePageRange1, ulCodePageRange2 *)
  (* -- end of OpenType version 1 table *)
  let sxHeight = if version < 2 then 0 else pdf_unit unitsPerEm (read_short b) in
  let sCapHeight = if version < 2 then 0 else pdf_unit unitsPerEm (read_short b) in
    (sTypoAscender, sTypoDescender, sCapHeight, sxHeight, xAvgCharWidth)

let read_post_table b =
  discard_bytes b 4; (* discard version *)
  let italicangle, n = read_fixed b in
    italicangle

(* (nb bit 1 is actualy bit 0 etc.) *)
let calculate_flags symbolic italicangle =
  let italic = if italicangle <> 0 then 1 else 0 in 
  let symbolic, nonsymbolic = if symbolic then 1, 0 else 0, 1 in
    (italic lsl 6) lor (symbolic lsl 2) lor (nonsymbolic lsl 5)

let read_hhea_table b =
  discard_bytes b 34;
  read_ushort b (* numOfLongHorMetrics *)

let read_hmtx_table numOfLongHorMetrics b =
  Array.init
    numOfLongHorMetrics
    (fun _ -> let r = read_ushort b in ignore (read_short b); r)

(* Expand the subset of locations to include composites *)
let expand_composites_one mk_b loca glyfoffset locations =
  let rec read_components b =
    let componentFlags = read_ushort b in
    let glyphIndex = read_ushort b in
      if componentFlags land 0x0001 > 0 then discard_bytes b 4 else discard_bytes b 2;
      (if componentFlags land 0x0008 > 0 then discard_bytes b 2
      else if componentFlags land 0x0040 > 0 then discard_bytes b 4
      else if componentFlags land 0x0080 > 0 then discard_bytes b 8);
      if componentFlags land 0x0020 > 0 then glyphIndex::read_components b else [glyphIndex]
  in
  let expanded = 
    map
      (fun l ->
         let b = mk_b (i32toi (i32add glyfoffset loca.(l))) in
         let numberOfContours = read_short b in
         if numberOfContours < 0 then
           begin
             discard_bytes b 8; (* xMin, xMax, yMin, yMax *)
             l::read_components b
           end
         else
         [l])
      locations
  in
    sort compare (setify (flatten expanded))

let rec expand_composites mk_b loca glyfoffset locations =
  let expanded = expand_composites_one mk_b loca glyfoffset locations in
    if expanded = locations then expanded else expand_composites mk_b loca glyfoffset expanded

let write_loca_table subset cmap indexToLocFormat bs mk_b glyfoffset loca =
  let locnums = null_hash () in
    Hashtbl.add locnums 0 (); (* .notdef *)
    iter
      (fun u ->
         try
           let locnum = Hashtbl.find cmap u in
           if !dbg then Printf.printf "write_loca_table: Unicode U+%04X is at location number %i\n" u locnum;
           Hashtbl.add locnums locnum ()
         with
           Not_found -> ())
      subset;
  let locnums = expand_composites mk_b loca glyfoffset (sort compare (map fst (list_of_hashtbl locnums))) in
  let len = ref 0 in
  let write_entry loc position =
    match indexToLocFormat with
    | 0 -> len += 2; putval bs 16 (i32div position 2l)
    | 1 -> len += 4; putval bs 32 position
    | _ -> raise (Pdf.PDFError "Unknown indexToLocFormat in write_loca_table")
  in
  let pos = ref 0l in
  let pairs =
    map
      (fun loc ->
         let len = i32sub loca.(loc + 1) loca.(loc) in
         let r = (loc, !pos) in
           pos := i32add !pos len;
           r)
      (sort compare locnums)
  in
    let pairs = Array.of_list (pairs @ [(Array.length loca - 1, !pos)]) in
      Array.iteri
        (fun i (loc, off) ->
           if i <> Array.length pairs - 1 then
             begin
               write_entry loc off;
               let loc', off' = pairs.(i + 1) in
               for x = 0 to loc' - loc - 2 do write_entry (loc + x) off' done
             end
           else
             write_entry loc off)
        pairs;
      for x = 1 to padding !len do putval bs 8 0l done

(* Write the notdef glyf, and any others in the subset *)
let write_glyf_table subset cmap bs mk_b glyfoffset loca =
  if !dbg then Printf.printf "***write_glyf_table\n";
  let locnums = null_hash () in
    Hashtbl.add locnums 0 (); (* .notdef *)
    iter
      (fun u ->
         try
           let locnum = Hashtbl.find cmap u in
             if !dbg then Printf.printf "write_glyf_table: Unicode U+%04X is at loc num %i\n" u locnum;
             Hashtbl.add locnums locnum ()
         with
           Not_found -> ())
      subset;
  let locnums = expand_composites mk_b loca glyfoffset (sort compare (map fst (list_of_hashtbl locnums))) in
  if !dbg then
    (Printf.printf "We want glyfs for locations: ";
     iter (Printf.printf "%i ") locnums; Printf.printf "\n");
    let byteranges = map (fun x -> (loca.(x), loca.(x + 1))) locnums in
  if !dbg then
      (Printf.printf "Byte ranges: ";
      iter (fun (a, b) -> Printf.printf "(%li, %li) " a b) byteranges; Printf.printf "\n");
  let len = fold_left i32add 0l (map (fun (a, b) -> i32sub b a) byteranges) in
  let write_bytes bs a l =
    if !dbg then Printf.printf "glyf: write_bytes %li %li\n" a l;
    let b = mk_b (i32toi (i32add glyfoffset a)) in
      for x = 1 to i32toi l do putval bs 8 (getval_32 b 8) done
  in
    iter (fun (a, b) -> write_bytes bs a (i32sub b a)) byteranges;
    for x = 1 to padding (i32toi len) do putval bs 8 0l done;
    len

let write_cmap_table subset cmap bs =
  if !dbg then Printf.printf "***write_cmap_table\n";
  let glyphindexes =
    map (fun code -> try Hashtbl.find cmap code with Not_found -> 0) subset
  in
  putval bs 16 0l; (* table version number *)
  putval bs 16 1l; (* number of encoding tables *)
  putval bs 16 1l; (* platform ID *)
  putval bs 16 0l; (* platform encoding ID *)
  putval bs 32 12l; (* subtable offset = 12 bytes from beginning of table *)
  putval bs 16 6l; (* Table format 6 *)
  putval bs 16 (i32ofi (10 + 2 * length glyphindexes)); (* subtable length *)
  putval bs 16 0l;
  putval bs 16 33l; (* first character code *)
  putval bs 16 (i32ofi (length glyphindexes)); (* number of character codes *)
  iter (fun gi -> putval bs 16 (i32ofi gi)) glyphindexes; (* glyph indexes *)
  let len = i32ofi (22 + 2 * length glyphindexes) in
  for x = 1 to padding (i32toi len) do putval bs 8 0l done;
  len

let calculate_widths unitsPerEm encoding firstchar lastchar subset cmapdata hmtxdata =
  (* For widths, we need the unicode code, not the unencoded byte *)
  let unicode_codepoint_of_pdfcode encoding_table glyphlist_table p =
    try
      hd (Hashtbl.find glyphlist_table (Hashtbl.find encoding_table p))
    with
      Not_found -> 0
  in
  if lastchar < firstchar then Cpdferror.error "lastchar < firstchar" else
  (*if !dbg then iter (fun (a, b) -> Printf.printf "%i -> %i\n" a b) (sort compare (list_of_hashtbl cmapdata));*)
  let encoding_table = Pdftext.table_of_encoding encoding in
  let glyphlist_table = Pdfglyphlist.glyph_hashes () in
  Array.init
    (lastchar - firstchar + 1)
    (fun pos ->
       let code = pos + firstchar in
       if !dbg then Printf.printf "code %i --> " code;
       let code = unicode_codepoint_of_pdfcode encoding_table glyphlist_table code in
       if !dbg then Printf.printf "unicode %i --> " code;
       if not (mem code subset) then 0 else
       try
         let glyphnum = Hashtbl.find cmapdata code in
           if !dbg then Printf.printf "glyph number %i --> " glyphnum;
           (* If it fails, we are a monospaced font. Pick the last hmtxdata entry. *)
           let width = try hmtxdata.(glyphnum) with _ -> hmtxdata.(Array.length hmtxdata - 1) in
           if !dbg then Printf.printf "width %i\n" width;
             pdf_unit unitsPerEm width
       with e -> if !dbg then Printf.printf "no width for %i\n" code; pdf_unit unitsPerEm hmtxdata.(0))

let calculate_width_higher unitsPerEm firstchar lastchar subset cmapdata hmtxdata =
 let subset = Array.of_list subset in
   Array.init
     (lastchar - firstchar + 1)
     (fun pos ->
        try
          let glyphnum = Hashtbl.find cmapdata subset.(pos) in
          if !dbg then Printf.printf "glyph number %i --> " glyphnum;
            (* If it fails, we are a monospaced font. Pick the last hmtxdata entry. *)
            let width = try hmtxdata.(glyphnum) with _ -> hmtxdata.(Array.length hmtxdata - 1) in
            if !dbg then Printf.printf "width %i\n" width;
              pdf_unit unitsPerEm width
        with
          Not_found -> pdf_unit unitsPerEm hmtxdata.(0))

let calculate_maxwidth unitsPerEm hmtxdata =
  pdf_unit unitsPerEm (hd (sort (fun a b -> compare b a) (Array.to_list hmtxdata)))

let subset_font major minor tables indexToLocFormat subset encoding cmap loca mk_b glyfoffset data =
  let tables = Array.of_list (sort (fun (_, _, o, _) (_, _, o', _) -> compare o o') tables) in
  let tablesout = ref [] in
  let cut = ref 0l in
  Array.iteri
    (fun i (tag, checkSum, offset, ttlength) ->
      if !dbg then Printf.printf "tag = %li = %s, offset = %li\n" tag (string_of_tag tag) offset;
      if mem (string_of_tag tag) required_tables then
        tablesout := (tag, checkSum, i32sub offset !cut, ttlength)::!tablesout
      else
        if i < Array.length tables - 1 then
          cut := i32add !cut (match tables.(i + 1) with (_, _, offset', _) -> i32sub offset' offset))
    tables;
  let header_size_reduction = i32ofi (16 * (Array.length tables - length !tablesout)) in
  let glyf_table_size_reduction = ref 0l in
  let cmap_table_size_reduction = ref 0l in
  let newtables =
    Array.of_list
      (map
        (fun (tag, checksum, offset, ttlength) ->
          let ttlength =
            if string_of_tag tag = "glyf" then
              let bs = make_write_bitstream () in
                let newlen = write_glyf_table subset cmap bs mk_b glyfoffset loca in
                let paddedlen = i32ofi (bytes_size (bytes_of_write_bitstream bs)) in
                  glyf_table_size_reduction := i32sub (i32add ttlength (padding32 ttlength)) paddedlen;
                  newlen
              else if string_of_tag tag = "cmap" && encoding = Pdftext.ImplicitInFontFile then
                let bs = make_write_bitstream () in
                  let newlen = write_cmap_table subset cmap bs in
                  let paddedlen = i32ofi (bytes_size (bytes_of_write_bitstream bs)) in
                    cmap_table_size_reduction := i32sub (i32add ttlength (padding32 ttlength)) paddedlen;
                    newlen
              else
                ttlength
          in
            (* Don't reduce by a table size reduction we have just set, but otherwise do. *)
            let offset' =
              i32sub
                (i32sub offset header_size_reduction)
                (if string_of_tag tag = "glyf" then !cmap_table_size_reduction else
                 if string_of_tag tag = "cmap" then !glyf_table_size_reduction else
                   i32add !cmap_table_size_reduction !glyf_table_size_reduction)
            in
              (tag, checksum, offset', ttlength))
        (rev !tablesout))
  in
  if !dbg then Printf.printf "***Reduced:\n";
  Array.iter
    (fun (tag, checkSum, offset, ttlength) -> 
      if !dbg then
         Printf.printf
           "tag = %li = %s, offset = %li, length = %li\n" tag (string_of_tag tag) offset ttlength)
    newtables;
  let bs = make_write_bitstream () in
  (* table directory *)
  let numtables = Array.length newtables in
  putval bs 16 (i32ofi major);
  putval bs 16 (i32ofi minor);
  putval bs 16 (i32ofi numtables); (* numTables *)
  putval bs 16 (i32ofi (16 * pow2lt numtables)); (* searchRange *)
  putval bs 16 (i32ofi (int_of_float (log (float_of_int (pow2lt numtables))))); (* entrySelector *)
  putval bs 16 (i32ofi (numtables * 16)); (* rangeShift *)
  Array.iter
    (fun (tag, checkSum, offset, ttlength) ->
      putval bs 32 tag;
      putval bs 32 checkSum;
      putval bs 32 offset;
      putval bs 32 ttlength)
    newtables;
  (* find each table in original data, calculating the length from the next offset.
     On the last, copy until we run out of data *)
  let findtag tag =
    let off = ref 0l in
    let len = ref None in
    begin try
      for x = 0 to Array.length tables - 1 do
        let t, _, offset, _ = tables.(x) in
          if t = tag then
            begin
              off := offset; 
              if x < Array.length tables - 1 then
                len := Some (let _, _, nextoffset, _ = tables.(x + 1) in i32sub nextoffset offset);
              raise Exit
            end
      done;
      Cpdferror.error "failed to find table"
    with
      Exit -> (!off, !len)
    end
  in
  Array.iter
    (fun (tag, _, _, _) ->
      if !dbg then Printf.printf "Writing %s table\n" (string_of_tag tag);
      if string_of_tag tag = "loca" then
        write_loca_table subset cmap indexToLocFormat bs mk_b glyfoffset loca
      else if string_of_tag tag = "glyf" then
        ignore (write_glyf_table subset cmap bs mk_b glyfoffset loca)
      else if string_of_tag tag = "cmap" && encoding = Pdftext.ImplicitInFontFile then
        ignore (write_cmap_table subset cmap bs)
      else
        match findtag tag with
        | (og_off, Some len) ->
            let b = mk_b (i32toi og_off) in
              for x = 0 to i32toi len - 1 do putval bs 8 (getval_32 b 8) done
        | (og_off, None) ->
            let b = mk_b (i32toi og_off) in
              try
                while true do putval bs 8 (getval_32 b 8) done
              with
                _ -> ())
    newtables;
  bytes_of_write_bitstream bs

let write_font filename data =
  let fh = open_out_bin filename in
    output_string fh (string_of_bytes data);
    close_out fh

(* Kerning. We read pair adjustments from the 'kern' feature of the GPOS table or,
   if there is none for the script in question, from the older kern table. This is
   the choice made by other text shapers. We do not support contextual kerning in
   GPOS tables, nor kern subtables other than simple lists of pairs. *)

(* Unsigned and signed 16 bit, and unsigned 32 bit, big-endian values. *)
let u16 data p = (bget data p lsl 8) lor bget data (p + 1)
let s16 data p = let x = u16 data p in if x > 32767 then x - 65536 else x
let u32 data p = (u16 data p lsl 16) lor u16 data (p + 2)

(* Binary search. [compare_at i] is negative if the item sought is before item i,
   positive if after. *)
let binary_search n compare_at =
  let rec search lo hi =
    if lo >= hi then None else
      let mid = (lo + hi) / 2 in
        match compare_at mid with
        | 0 -> Some mid
        | c when c < 0 -> search lo mid
        | _ -> search (mid + 1) hi
  in
    search 0 n

(* Find the range record (start, end, value) containing a glyph. *)
let find_range data p n g =
  let record i = p + 6 * i in
    binary_search n
      (fun i -> if g < u16 data (record i) then -1 else if g > u16 data (record i + 2) then 1 else 0)
  |> Option.map record

(* The coverage index of a glyph, if it is covered. *)
let coverage_index data p g =
  let n = u16 data (p + 2) in
    match u16 data p with
    | 1 -> binary_search n (fun i -> compare g (u16 data (p + 4 + 2 * i)))
    | 2 -> Option.map (fun r -> u16 data (r + 4) + g - u16 data r) (find_range data (p + 4) n g)
    | _ -> None

(* The class of a glyph. Any glyph not mentioned is in class 0. *)
let glyph_class data p g =
  match u16 data p with
  | 1 ->
      let i = g - u16 data (p + 2) in
        if i >= 0 && i < u16 data (p + 4) then u16 data (p + 6 + 2 * i) else 0
  | 2 ->
      begin match find_range data (p + 4) (u16 data (p + 2)) g with
      | Some r -> u16 data (r + 4)
      | None -> 0
      end
  | _ -> 0

(* Apply a pair adjustment subtable, returning the adjustment to the advance of
   the first glyph, or None if the subtable does not apply to this pair. *)
let gpos_pair data p g g' =
  let format1, format2 = u16 data (p + 4), u16 data (p + 6) in
  (* Value records contain only those fields whose bit is set. *)
  let rec size f = if f = 0 then 0 else 2 * (f land 1) + size (f lsr 1) in
  let size1, size2 = size format1, size format2 in
  let advance r = if format1 land 4 = 0 then 0 else s16 data (r + size (format1 land 3)) in
    match coverage_index data (p + u16 data (p + 2)) g with
    | None -> None
    | Some i ->
        match u16 data p with
        | 1 ->
            let set = p + u16 data (p + 10 + 2 * i) in
            let record i = set + 2 + (2 + size1 + size2) * i in
              binary_search (u16 data set) (fun i -> compare g' (u16 data (record i)))
              |> Option.map (fun i -> advance (record i + 2))
        | 2 ->
            let class1 = glyph_class data (p + u16 data (p + 8)) g in
            let class2 = glyph_class data (p + u16 data (p + 10)) g' in
            let class1count, class2count = u16 data (p + 12), u16 data (p + 14) in
              if class1 >= class1count || class2 >= class2count then None else
                Some (advance (p + 16 + (class1 * class2count + class2) * (size1 + size2)))
        | _ -> None

(* Lookups for the kern feature for a script, given as a tag. Each is a list of
   the positions of its pair adjustment subtables. *)
let gpos_kern_lookups data gpos script =
  let tag p = String.init 4 (fun i -> char_of_int (bget data (p + i))) in
  let list_at p = map (fun i -> u16 data (p + 2 + 2 * i)) (indx0 (many () (u16 data p))) in
  (* Script and feature lists are of (tag, offset) records. *)
  let records p = map (fun i -> (tag (p + 2 + 6 * i), p + u16 data (p + 6 + 6 * i))) (indx0 (many () (u16 data p))) in
  let scripts = records (gpos + u16 data (gpos + 4)) in
  let features = Array.of_list (records (gpos + u16 data (gpos + 6))) in
  let lookuplist = gpos + u16 data (gpos + 8) in
    match List.find_map (fun s -> lookup s scripts) [script; "DFLT"; "dflt"; "latn"] with
    | None -> []
    | Some s when u16 data s = 0 -> [] (* No default language *)
    | Some s ->
        let langsys = s + u16 data s in
        let kern_features =
          option_map
            (fun i -> match features.(i) with ("kern", p) -> Some p | _ -> None)
            (list_at (langsys + 4))
        in
        let lookups = setify (flatten (map (fun p -> list_at (p + 2)) kern_features)) in
          map
            (fun l ->
              let l = lookuplist + u16 data (lookuplist + 2 + 2 * l) in
                option_map
                  (fun offset ->
                    let p = l + offset in
                      match u16 data l with
                      | 2 -> Some p
                      | 9 when u16 data (p + 2) = 2 -> Some (p + u32 data (p + 4))
                      | _ -> None)
                  (list_at (l + 4)))
            (sort compare lookups)

let gpos_kern data lookups g g' =
  (* In each lookup, only the first subtable to apply is used. *)
  sum
    (map
      (fun subtables ->
        match List.find_map (fun p -> gpos_pair data p g g') subtables with
        | Some k -> k
        | None -> 0)
      lookups)

(* The (position, number of pairs, override) of each horizontal list of pairs in a
   kern table, which may be in the original format or Apple's. *)
let kern_subtables data p =
  let apple = u16 data p = 1 in
  let rec subtables n p =
    if n = 0 then [] else
      let len, header, format, horizontal, override =
        if apple then
          let flags = bget data (p + 4) in
            u32 data p, 8, bget data (p + 5), flags land 0xE0 = 0, false
        else
          let flags = bget data (p + 5) in
            u16 data (p + 2), 6, bget data (p + 4), flags land 7 = 1, flags land 8 <> 0
      in
      let rest = if n = 1 then [] else subtables (n - 1) (p + len) in
        if format = 0 && horizontal
          then (p + header + 8, u16 data (p + header), override)::rest
          else rest
  in
    if apple then subtables (u32 data (p + 4)) (p + 8) else subtables (u16 data (p + 2)) (p + 4)

let table_kern data subtables g g' =
  fold_left
    (fun total (p, n, override) ->
      let record i = p + 6 * i in
        match
          binary_search n
            (fun i -> compare (g, g') (u16 data (record i), u16 data (record i + 2)))
        with
        | Some i -> let k = s16 data (record i + 4) in if override then k else total + k
        | None -> total)
    0
    subtables

(* The OpenType tag for the script of a letter. None for characters common to
   several scripts, such as punctuation. *)
let script_of_codepoint u =
  let within (a, b) = u >= a && u <= b in
    if List.exists within [(0x41, 0x5A); (0x61, 0x7A); (0xC0, 0xD6); (0xD8, 0xF6); (0xF8, 0x2B8); (0x1E00, 0x1EFF); (0xFB00, 0xFB06)] then Some "latn"
    else if List.exists within [(0x370, 0x3FF); (0x1F00, 0x1FFF)] then Some "grek"
    else if List.exists within [(0x400, 0x52F); (0x1C80, 0x1C8F); (0x2DE0, 0x2DFF); (0xA640, 0xA69F)] then Some "cyrl"
    else if within (0x530, 0x58F) then Some "armn"
    else if within (0x10A0, 0x10FF) then Some "geor"
    else None

(* We do not lay out right-to-left text, so do not kern it. *)
let is_right_to_left u =
     u >= 0x590 && u <= 0x8FF || u >= 0xFB1D && u <= 0xFDFF
  || u >= 0xFE70 && u <= 0xFEFF || u >= 0x10800 && u <= 0x10FFF || u >= 0x1E800 && u <= 0x1EFFF

(* Build a function giving the kern between two unicode codepoints, in thousandths
   of the font size. Nothing is read until it is first used. *)
let make_kern data tables unitsPerEm glyphcodes =
  let table tag =
    List.find_map (fun (t, _, o, _) -> if string_of_tag t = tag then Some (i32toi o) else None) tables
  in
  let guard default f x =
    try f x with
      e -> Pdfe.log (Printf.sprintf "Bad kerning data in TrueType font: %s\n" (Printexc.to_string e)); default
  in
  let old_subtables =
    lazy (match table "kern" with None -> [] | Some p -> guard [] (kern_subtables data) p)
  in
  let lookups = null_hash () in
  let lookups_of_script script =
    match Hashtbl.find_opt lookups script with
    | Some l -> l
    | None ->
        let l = match table "GPOS" with None -> [] | Some p -> guard [] (gpos_kern_lookups data p) script in
          Hashtbl.add lookups script l;
          l
  in
  let find u u' =
    match Hashtbl.find_opt glyphcodes u, Hashtbl.find_opt glyphcodes u' with
    | Some g, Some g' when not (is_right_to_left u || is_right_to_left u') ->
        let script =
          match script_of_codepoint u, script_of_codepoint u' with
          | Some s, _ | None, Some s -> s
          | None, None -> "latn"
        in
          begin match lookups_of_script script with
          | [] -> table_kern data (Lazy.force old_subtables) g g'
          | l -> gpos_kern data l g g'
          end
    | _ -> 0
  in
  let cache = null_hash () in
    fun u u' ->
      match Hashtbl.find_opt cache (u, u') with
      | Some k -> k
      | None ->
          let k = pdf_unit unitsPerEm (guard 0 (find u) u') in
            Hashtbl.add cache (u, u') k;
            k

let find_main encoding subset =
  if test_subsetting then (take subset 3, [drop subset 3]) else
    let encoding_table = Pdftext.table_of_encoding encoding in
    let first, rest =
      List.partition
        (fun u -> try ignore (Hashtbl.find encoding_table u); true with Not_found -> false)
        subset
    in
      (first, splitinto 224 rest)

let collecting_cmaps = ref false
let collected_cmaps = ref []

let parse ~subset data encoding =
  let mk_b byte_offset =
    if byte_offset < 0 || byte_offset > bytes_size data then
      raise (Pdf.PDFError "Bad table offset in TrueType font");
    bitbytes_of_input (let i = input_of_bytes data in i.seek_in byte_offset; i)
  in
  let b = mk_b 0 in
  let major, minor = read_fixed b in
  let numTables = read_ushort b in
  let searchRange = read_ushort b in
  let entrySelector = read_ushort b in
  let rangeShift = read_ushort b in
    if !dbg then Printf.printf "numTables = %i, searchRange = %i, entrySelector = %i, rangeShift = %i\n"
      numTables searchRange entrySelector rangeShift;
    let tables = ref [] in
      for x = 1 to numTables do
        let tag = read_ulong b in
        let checkSum = read_ulong b in
        let offset = read_ulong b in
        let ttlength = read_ulong b in
          if !dbg then Printf.printf "tag = %li = %s, checkSum = %li, offset = %li, ttlength = %li\n"
          tag (string_of_tag tag) checkSum offset ttlength;
          tables =| (tag, checkSum, offset, ttlength);
      done;
      let headoffset, headlength =
        match keep (function (t, _, _, _) -> string_of_tag t = "head") !tables with
        | (_, _, o, l)::_ -> o, l
        | [] -> raise (Pdf.PDFError "No maxp table found in TrueType font")
      in
      let b = mk_b (i32toi headoffset) in
        discard_bytes b 18;
        let unitsPerEm = read_ushort b in
          discard_bytes b 16;
          let minx = pdf_unit unitsPerEm (read_short b) in
          let miny = pdf_unit unitsPerEm (read_short b) in
          let maxx = pdf_unit unitsPerEm (read_short b) in
          let maxy = pdf_unit unitsPerEm (read_short b) in
            discard_bytes b 6;
            let indexToLocFormat = read_short b in
            let _ (*glyphDataFormat*) = read_short b in
            let os2 =
              match keep (function (t, _, _, _) -> string_of_tag t = "OS/2") !tables with
              | (_, _, o, l)::_ -> Some (o, l)
              | [] -> None
            in
            let ascent, descent, capheight, xheight, avgwidth =
              match os2 with
              | None ->
                  if !collecting_cmaps then (0, 0, 0, 0, 0) else
                    raise (Pdf.PDFError "No os/2 table found in truetype font")
              | Some (o, l) -> let b = mk_b (i32toi o) in read_os2_table unitsPerEm b (i32toi l)
            in
            let italicangle =
              match keep (function (t, _, _, _) -> string_of_tag t = "post") !tables with
              | (_, _, o, _)::_ -> read_post_table (mk_b (i32toi o))
              | _ -> 0
            in
            if !dbg then
              Printf.printf "ascent %i descent %i capheight %i xheight %i avgwidth %i\n"
                ascent descent capheight xheight avgwidth;
            let cmap =
              match keep (function (t, _, _, _) -> string_of_tag t = "cmap") !tables with
              | (_, _, o, l)::_ -> Some (o, l)
              | [] -> None
            in
            let glyphcodes = ref (null_hash ()) in
              begin match cmap with
              | None ->
                  for x = 0 to 255 do Hashtbl.add !glyphcodes x x done
              | Some (cmapoffset, cmaplength) -> 
                  let b = mk_b (i32toi cmapoffset) in
                    let cmap_version = read_ushort b in
                    let num_encoding_tables = read_ushort b in
                      if !dbg then Printf.printf "cmap version %i. There are %i encoding tables\n"
                        cmap_version num_encoding_tables;
                      for x = 1 to num_encoding_tables do
                        let platform_id = read_ushort b in
                        let encoding_id = read_ushort b in
                        let subtable_offset = read_ulong b in
                          if !dbg then Printf.printf "subtable %i. platform_id = %i, encoding_id = %i, subtable_offset = %li\n"
                            x platform_id encoding_id subtable_offset;
                        collected_cmaps := (platform_id, encoding_id)::!collected_cmaps;
                        let b = mk_b (i32toi cmapoffset + i32toi subtable_offset) in
                        let fmt = read_ushort b in
                        let lngth = read_ushort b in
                        let version = read_ushort b in
                          if !dbg then Printf.printf "subtable has format %i, length %i, version %i\n" fmt lngth version;
                        let got_glyphcodes = read_encoding_table fmt lngth version b in
                          Hashtbl.iter (Hashtbl.add !glyphcodes) got_glyphcodes
                      done;
              end;
              let maxpoffset, maxplength =
                match keep (function (t, _, _, _) -> string_of_tag t = "maxp") !tables with
                | (_, _, o, l)::_ -> o, l
                | [] -> raise (Pdf.PDFError "No maxp table found in TrueType font")
              in
              let b = mk_b (i32toi maxpoffset) in
                let mmajor, mminor = read_fixed b in
                let numGlyphs = read_ushort b in
                  if !dbg then Printf.printf "maxp table version %i.%i: This font has %i glyphs\n" mmajor mminor numGlyphs;
              let locaoffset, localength =
                match keep (function (t, _, _, _) -> string_of_tag t = "loca") !tables with
                | (_, _, o, l)::_ -> o, l
                | [] -> raise (Pdf.PDFError "No loca table found in TrueType font")
              in
              let subset_1, subsets_2 = find_main encoding subset in
              let flags_1 = calculate_flags false italicangle in
              let flags_2 = calculate_flags true italicangle in
              if subset_1 = [] then raise (Pdf.PDFError "Cpdftruetype: Refusing to create font with no characters") else
              let firstchar_1, lastchar_1 = extremes (sort compare subset_1) in
              let firstchars_2, lastchars_2 = split (map (fun subset -> (33, length subset + 33 - 1)) subsets_2) in
              let numOfLongHorMetrics =
                match keep (function (t, _, _, _) -> string_of_tag t = "hhea") !tables with
                | (_, _, o, l)::_ -> let b = mk_b (i32toi o) in read_hhea_table b
                | _ -> 0
              in
              let hmtxdata =
                match keep (function (t, _, _, _) -> string_of_tag t = "hmtx") !tables with
                | (_, _, o, _)::_ -> read_hmtx_table numOfLongHorMetrics (mk_b (i32toi o))
                | [] -> raise (Pdf.PDFError "No hmtx table found in TrueType font")
              in
              let widths_1 =
                calculate_widths unitsPerEm encoding firstchar_1 lastchar_1 subset_1 !glyphcodes hmtxdata
              in
              let widths_2 =
                map3
                  (fun f l s -> calculate_width_higher unitsPerEm f l s !glyphcodes hmtxdata)
                  firstchars_2 lastchars_2 subsets_2
              in
              let maxwidth = calculate_maxwidth unitsPerEm hmtxdata in
              let stemv = 0 in
              let b = mk_b (i32toi locaoffset) in
              let loca = read_loca_table indexToLocFormat numGlyphs b in
              let glyfoffset, glyflength =
                match keep (function (t, _, _, _) -> string_of_tag t = "glyf") !tables with
                | (_, _, o, l)::_ -> o, l
                | [] -> raise (Pdf.PDFError "No glyf table found in TrueType font")
              in
              let main_subset =
                subset_font major minor !tables indexToLocFormat subset_1
                encoding !glyphcodes loca mk_b glyfoffset data
              in
              let seconds_subsets =
                map
                  (fun subset ->
                     subset_font
                       major minor !tables indexToLocFormat subset Pdftext.ImplicitInFontFile
                       !glyphcodes loca mk_b glyfoffset data)
                  subsets_2
              in
              let seconds_tounicodes =
                map
                  (fun subset ->
                     if subset = [] then None else
                        let h = null_hash () in
                          iter2
                            (fun n u ->
                               let s = implode (tl (tl (explode (Pdftext.utf16be_of_codepoints [u])))) in
                                 Hashtbl.add h n s)
                            (map (( + ) 33) (indx0 subset))
                            subset;
                          Some h)
                    subsets_2
              in
              let kern = make_kern data !tables unitsPerEm !glyphcodes in
              let missing_from subset =
                lose (fun u -> match Hashtbl.find_opt !glyphcodes u with None | Some 0 -> false | _ -> true) subset
              in
              let one = 
                {flags = flags_1; minx; miny; maxx; maxy; italicangle; ascent; descent;
                 capheight; stemv; xheight; avgwidth; maxwidth; firstchar = firstchar_1;
                 lastchar = lastchar_1; widths = widths_1; subset_fontfile = main_subset;
                 subset = subset_1; tounicode = None; kern; missing = missing_from subset_1}
              in
              let twos =
                map6
                 (fun firstchar lastchar widths subset_fontfile subset tounicode ->
                   {flags = flags_2; minx; miny; maxx; maxy; italicangle; ascent; descent;
                    capheight; stemv; xheight; avgwidth; maxwidth; firstchar; lastchar;
                    widths; subset_fontfile; subset; tounicode; kern; missing = missing_from subset})
                 firstchars_2 lastchars_2 widths_2 seconds_subsets subsets_2 seconds_tounicodes
              in
                if !dbg then (Printf.printf "\nMain subset:\n"; debug_t one);
                if !dbg then write_font "one.ttf" one.subset_fontfile;
                if !dbg && twos <> [] then (Printf.printf "\nHigher subset:\n"; debug_t (hd twos));
                if !dbg && twos <> [] then write_font "two.ttf" (hd twos).subset_fontfile;
                one::twos

let parse ~subset data encoding =
  try parse ~subset data encoding with
    e -> raise (Cpdferror.error ("Failed to parse TrueType font: " ^ Printexc.to_string e))

(** Return the list of cmaps from a font file (used for PDF/UA verification). *)
let cmaps data =
  set collecting_cmaps;
  collected_cmaps := [];
  let _ = try ignore (parse ~subset:[] data Pdftext.WinAnsiEncoding) with e -> () in
  clear collecting_cmaps;
  !collected_cmaps
