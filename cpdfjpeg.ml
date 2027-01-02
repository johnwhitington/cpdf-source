open Pdfutil
open Pdfio
open Cpdferror

let get bs i = if i >= bytes_size bs then error "Bad JPEG: data ends early" else bget bs i

let get16 bs i = get bs i * 256 + get bs (i + 1)

(* The next marker at or after i, and the position following it. This skips
   fill bytes, any stray data between segments, and entropy-coded data. *)
let rec next_marker bs i =
  if get bs i <> 0xFF then next_marker bs (i + 1) else
    match get bs (i + 1) with
    | 0xFF -> next_marker bs (i + 1)
    | 0x00 -> next_marker bs (i + 2)
    | m -> (m, i + 2)

(* TEM, RSTn and SOI have no length or data. *)
let standalone m = m = 0x01 || m >= 0xD0 && m <= 0xD8

let skip_segment bs m i =
  if standalone m then i else
    let length = get16 bs i in
      if length < 2 then error "Bad JPEG: bad segment length" else i + length

(* Return the width, height, and number of components of a JPEG image. We walk
   the marker segments until we reach the frame header, whichever of the coding
   processes (baseline, progressive etc.) it is for. No particular application
   segment (JFIF, Exif, Adobe...) need be present. A frame header inside an
   embedded thumbnail is never seen, because it is within the data of a
   segment. *)
let jpeg_info bs =
  (* If the height in the frame header is zero, it is given by a DNL segment
     following the first scan. *)
  let rec find_dnl i =
    match next_marker bs i with
    | 0xDC, i -> get16 bs (i + 2)
    | 0xD9, _ -> error "Bad JPEG: no height"
    | m, i -> find_dnl (skip_segment bs m i)
  in
  let rec find_frame i =
    match next_marker bs i with
    (* SOF0-SOF15, less DHT, JPG, and DAC. Also DHP, for hierarchical JPEGs. *)
    | (0xC0 | 0xC1 | 0xC2 | 0xC3 | 0xC5 | 0xC6 | 0xC7 | 0xC9 | 0xCA | 0xCB | 0xCD | 0xCE | 0xCF | 0xDE) as m, i ->
        let h = get16 bs (i + 3) in
        let w = get16 bs (i + 5) in
          (w, (if h = 0 then find_dnl (skip_segment bs m i) else h), get bs (i + 7))
    | (0xD9 | 0xDA), _ -> error "Bad JPEG: no frame header"
    | m, i -> find_frame (skip_segment bs m i)
  in
    if bytes_size bs < 2 || get16 bs 0 <> 0xFFD8 then error "Not a JPEG file" else
      match find_frame 2 with
      | (0, _, _) | (_, 0, _) -> error "Bad JPEG: zero width or height"
      | info -> info

let jpeg_dimensions bs =
  let w, h, _ = jpeg_info bs in (w, h)

(* Is there an Adobe APP14 segment before the first scan? *)
let jpeg_has_adobe_marker bs =
  let rec find i =
    match next_marker bs i with
    | (0xD9 | 0xDA), _ -> false
    | 0xEE, i when get16 bs i >= 7 && map (fun n -> char_of_int (get bs (i + n))) [2; 3; 4; 5; 6] = explode "Adobe" -> true
    | m, i -> find (skip_segment bs m i)
  in
    find 2

(* The Exif orientation, 1 to 8. Exif data is a TIFF file, in which the
   orientation is an entry in the first directory. If there is no orientation,
   or the data is malformed, it is 1, i.e. upright. *)
let jpeg_orientation bs =
  let orientation_of_exif start stop =
    let get i = if i < start || i >= stop then raise Exit else bget bs i in
    let little =
      match get start, get (start + 1) with
      | 0x49, 0x49 -> true
      | 0x4D, 0x4D -> false
      | _ -> raise Exit
    in
    let get16 i = if little then get i + get (i + 1) * 256 else get i * 256 + get (i + 1) in
    let get32 i = if little then get16 i + get16 (i + 2) * 65536 else get16 i * 65536 + get16 (i + 2) in
    let directory = start + get32 (start + 4) in
    let entries = get16 directory in
    let rec find n =
      if n = entries then 1 else
        let entry = directory + 2 + n * 12 in
          if get16 entry <> 0x0112 then find (n + 1) else
            (* A single SHORT, held in the entry itself *)
            match get16 (entry + 2), get16 (entry + 8) with
            | 3, o when o >= 1 && o <= 8 -> o
            | _ -> 1
    in
      find 0
  in
  let rec find i =
    match next_marker bs i with
    | (0xD9 | 0xDA), _ -> 1
    | 0xE1, i when get16 bs i >= 8 && map (fun n -> get bs (i + n)) [2; 3; 4; 5; 6; 7] = [0x45; 0x78; 0x69; 0x66; 0; 0] ->
        orientation_of_exif (i + 8) (min (bytes_size bs) (i + get16 bs i))
    | m, i -> find (skip_segment bs m i)
  in
    try find 2 with _ -> 1
