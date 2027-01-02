(* Read PNGs. A non-interlaced PNG may
   be loaded into a PDF simply by extracting its width and height from the
   IHDR, and concatenating all its IDAT data sections together, and specifying
   the appropriate Filter and Predictor.*)
open Pdfutil
open Pdfio

type t =
  {width : int;
   height : int;
   bitdepth : int;
   colortype : int;
   palette : bytes option;
   transparency : bytes option;
   idat : bytes}

(* Writing *)
let tbl =
  ref ([||] : int32 array)

let mktbl () =
  let f n =
    let a = ref (i32ofi n) in
      for _ = 0 to 7 do
        a := lxor32 (lsr32 !a 1) (land32 0xEDB88320l (i32succ (lnot32 (land32 !a 1l))))
      done;
      !a
  in
    tbl := Array.init 256 f

let update crc buf len =
  let a = ref crc in
    for n = 0 to len - 1 do
      let e = i32ofi (int_of_char buf.[n]) in
        a := lxor32 !tbl.(i32toi (land32 (lxor32 !a e) 0xFFl)) (lsr32 !a 8)
    done;
    !a

let bytes_of_word x =
  i32toi (sr32 x 24),
  i32toi (land32 0x000000FFl (sr32 x 16)),
  i32toi (land32 0x000000FFl (sr32 x 8)),
  i32toi (land32 0x000000FFl x)

let output_bytes_of_word o w =
  let a, b, c, d = bytes_of_word w in
    o.output_byte a;
    o.output_byte b;
    o.output_byte c;
    o.output_byte d

let write_crc o ctype cdata =
  let crc = update 0xFFFFFFFFl ctype 4 in
  let crc = update crc cdata (String.length cdata) in
  let crc = lnot32 crc in
    output_bytes_of_word o crc

let write_chunk o ctype data =
  output_bytes_of_word o (i32ofi (Bytes.length data));
  for x = 0 to 3 do o.output_byte (int_of_char ctype.[x]) done;
  o.output_string (Bytes.unsafe_to_string data);
  write_crc o ctype (Bytes.unsafe_to_string data)

let write_word b x n =
  let p, q, r, s = bytes_of_word n in
    Bytes.set b x (char_of_int p);
    Bytes.set b (x + 1) (char_of_int q);
    Bytes.set b (x + 2) (char_of_int r);
    Bytes.set b (x + 3) (char_of_int s)

let write_png png o =
  if bytes_size png.idat > 1073741823 then raise (Invalid_argument "write_png: too large") else
  if Array.length !tbl = 0 then mktbl ();
  o.output_string "\137\080\078\071\013\010\026\010";
  let ihdr = Bytes.make 13 '\000' in
  write_word ihdr 0 (i32ofi png.width);
  write_word ihdr 4 (i32ofi png.height);
  Bytes.set ihdr 8 (char_of_int png.bitdepth); (* bit depth *)
  Bytes.set ihdr 9 (char_of_int png.colortype); (* colour type *)
  Bytes.set ihdr 10 (char_of_int 0); (* compression method *)
  Bytes.set ihdr 11 (char_of_int 0); (* filter method *)
  Bytes.set ihdr 12 (char_of_int 0); (* interlace method *)
  write_chunk o "IHDR" ihdr;
  write_chunk o "IDAT" (Bytes.unsafe_of_string (string_of_bytes png.idat));
  write_chunk o "IEND" (Bytes.create 0)

(* Reading *)
let string_of_tag t =
  Printf.sprintf "%c%c%c%c"
    (char_of_int (i32toi (sr32 t 24)))
    (char_of_int (i32toi (land32 0x000000FFl (sr32 t 16))))
    (char_of_int (i32toi (land32 0x000000FFl (sr32 t 8))))
    (char_of_int (i32toi (land32 0x000000FFl t)))

let read_unsigned_4byte i =
  let a = i32ofi (i.input_byte ()) in
  let b = i32ofi (i.input_byte ()) in
  let c = i32ofi (i.input_byte ()) in
  let d = i32ofi (i.input_byte ()) in
    lor32 (lor32 (lsl32 a 24) (lsl32 b 16)) (lor32 (lsl32 c 8) d)

let read_chunk i =
  let chunklen = i32toi (read_unsigned_4byte i) in
  if chunklen < 0 || chunklen > i.in_channel_length - i.pos_in () then raise (Pdf.PDFError "read_chunk: bad chunk length") else
  let chunktype = read_unsigned_4byte i in
  let chunkdata = mkbytes chunklen in 
  setinit i chunkdata 0 chunklen;
  let _ (* crc *) = read_unsigned_4byte i in
    (string_of_tag chunktype, chunkdata) 

let concat_bytes ss =
  let total_length = sum (map bytes_size ss) in
    let s' = mkbytes total_length in
      let p = ref 0 in
        iter
          (fun s ->
             for x = 0 to bytes_size s - 1 do bset_unsafe s' !p (bget_unsafe s x); incr p done)
          ss;
        s'

(* The Adam7 passes: first column and row, column and row spacing. *)
let adam7 =
  [(0, 0, 8, 8); (4, 0, 8, 8); (0, 4, 4, 8); (2, 0, 4, 4); (0, 2, 2, 4); (1, 0, 2, 2); (0, 1, 1, 2)]

(* Turn interlaced image data into the equivalent non-interlaced data. *)
let deinterlace width height bitdepth colortype idat =
  let channels = match colortype with 2 -> 3 | 4 -> 2 | 6 -> 4 | _ -> 1 in
  let bits = channels * bitdepth in
  let stride w = (w * bits + 7) / 8 in
  let data = Pdfcodec.decode_flate idat in
  (* Each pass is a separate image, and may be empty. *)
  let passes =
    keep
      (fun (_, _, _, _, w, h) -> w > 0 && h > 0)
      (map
        (fun (x0, y0, dx, dy) -> (x0, y0, dx, dy, (width - x0 + dx - 1) / dx, (height - y0 + dy - 1) / dy))
        adam7)
  in
  if bytes_size data < sum (map (fun (_, _, _, _, w, h) -> (stride w + 1) * h) passes) then
    raise (Pdf.PDFError "too little image data");
  let out_stride = stride width in
  let out = mkbytes (out_stride * height) in
    for x = 0 to bytes_size out - 1 do bset out x 0 done;
    let pos = ref 0 in
      iter
        (fun (x0, y0, dx, dy, w, h) ->
           let size = (stride w + 1) * h in
           let pass = mkbytes size in
             blit_bytes data !pos pass 0 size;
             pos += size;
             let pass = Pdfcodec.decode_predictor 15 channels bitdepth w pass in
               for y = 0 to h - 1 do
                 let src = y * stride w in
                 let dst = (y0 + y * dy) * out_stride in
                   for x = 0 to w - 1 do
                     let x' = x0 + x * dx in
                       if bits >= 8 then
                         let n = bits / 8 in
                           for b = 0 to n - 1 do bset out (dst + x' * n + b) (bget pass (src + x * n + b)) done
                       else
                         let get_shift x = 8 - bits - (x * bits) mod 8 in
                         let v = (bget pass (src + x * bits / 8) lsr get_shift x) land ((1 lsl bits) - 1) in
                         let p = dst + x' * bits / 8 in
                           bset out p (bget out p lor (v lsl get_shift x'))
                   done
               done)
        passes;
      (* As the PNG specification recommends, filter only when samples are at
         least eight bits, and are not palette indices. *)
      let predictor = if bitdepth < 8 || colortype = 3 then 10 else 15 in
        Pdfcodec.encode_flate (Pdfcodec.encode_predictor predictor channels bitdepth width out)

let read_png ~importing i =
  try
    i.seek_in 0;
    if read_unsigned_4byte i <> 0x89504E47l || read_unsigned_4byte i <> 0x0D0A1A0Al then raise (Pdf.PDFError "read_png: not a PNG file") else
    let ihdr, ihdrdata = read_chunk i in
    if ihdr <> "IHDR" then raise (Pdf.PDFError "read_png: first table not IHDR") else
    let hdr = input_of_bytes ihdrdata in
    let width = read_unsigned_4byte hdr in
    let height = read_unsigned_4byte hdr in
    if width <= 0l || height <= 0l then raise (Pdf.PDFError "read_png: bad width or height") else
    let bitdepth = hdr.input_byte () in
    let colortype = hdr.input_byte () in
    if colortype <> 2 && colortype <> 0 && colortype <> 6 && colortype <> 4 && not (colortype = 3 && importing) then raise (Pdf.PDFError "read_png: only non-palette PNGs") else
    if importing && not (mem bitdepth (match colortype with 0 -> [1; 2; 4; 8; 16] | 3 -> [1; 2; 4; 8] | _ -> [8; 16])) then raise (Pdf.PDFError "read_png: bad bit depth") else
    let _ (*compressionmethod*) = hdr.input_byte () in
    let _ (*filtermethod*) = hdr.input_byte () in
    let interlacemethod = hdr.input_byte () in
    if interlacemethod <> 0 && not (interlacemethod = 1 && importing) then raise (Pdf.PDFError "read_png: interlaced PNGs not supported") else
    let idat = ref [] in
    let palette = ref None in
    let transparency = ref None in
      begin try
        while true do
          let chunkname, chunkdata = read_chunk i in
            match chunkname with
            | "IDAT" -> idat := chunkdata::!idat
            | "PLTE" -> palette := Some chunkdata
            | "tRNS" -> transparency := Some chunkdata
            | _ -> ()
        done
      with
        _ -> ()
      end;
      let width = i32toi width in
      let height = i32toi height in
      let idat = concat_bytes (rev !idat) in
      {width;
       height;
       colortype;
       bitdepth;
       palette = !palette;
       transparency = !transparency;
       idat = if interlacemethod = 1 then deinterlace width height bitdepth colortype idat else idat}
  with
    e -> raise (Pdf.PDFError (Printf.sprintf "read_png: failed on %s" (Printexc.to_string e)))

(* Use the pHYs chunk if it has a unit, or Exif data if not. *)
let png_resolution bs =
  let i = input_of_bytes bs in
  let rec chunks found =
    match read_chunk i with
    | exception _ -> found
    | "IEND", _ -> found
    | (("pHYs" | "eXIf") as name), data -> chunks ((name, data)::found)
    | _ -> chunks found
  in
    i.seek_in 8;
    let chunks = chunks [] in
      match lookup "pHYs" chunks, lookup "eXIf" chunks with
      | Some data, _ when bytes_size data = 9 && bget data 8 = 1 ->
          let data = input_of_bytes data in
          let x = i32toi (read_unsigned_4byte data) in
          let y = i32toi (read_unsigned_4byte data) in
            Some (float_of_int x *. 0.0254, float_of_int y *. 0.0254)
      | _, Some data -> Cpdfexif.resolution data 0 (bytes_size data)
      | _ -> None
