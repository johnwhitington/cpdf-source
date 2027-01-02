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

(* The data of each application segment before the first scan with the given
   marker and identifier, as start and stop positions, following the identifier.
   Stop if anything is malformed. *)
let application_segments bs marker identifier =
  let n = String.length identifier in
  let rec find found i =
    match
      match next_marker bs i with
      | (0xD9 | 0xDA), _ -> None
      | m, i ->
          let next = skip_segment bs m i in
          let matches =
            m = marker && next >= i + 2 + n && next <= bytes_size bs
            && List.for_all (fun x -> get bs (i + 2 + x) = int_of_char identifier.[x]) (indx0 (explode identifier))
          in
            Some (next, if matches then (i + 2 + n, next)::found else found)
    with
    | None | exception _ -> rev found
    | Some (next, found) -> find found next
  in
    find [] 2

let exif_segments bs = application_segments bs 0xE1 "Exif\000\000"

let jpeg_orientation bs =
  match exif_segments bs with
  | (start, stop)::_ -> Cpdfexif.orientation bs start stop
  | [] -> 1

(* The JFIF density may have no unit, giving only the shape of the pixels. If so,
   or there is no JFIF segment, we look in the Exif data. *)
let jpeg_resolution bs =
  let of_jfif =
    match application_segments bs 0xE0 "JFIF\000" with
    | (start, stop)::_ when stop - start >= 7 ->
        let x, y = float_of_int (get16 bs (start + 3)), float_of_int (get16 bs (start + 5)) in
          begin match get bs (start + 2) with
          | _ when x = 0. || y = 0. -> None
          | 1 -> Some (x, y)
          | 2 -> Some (x *. 2.54, y *. 2.54)
          | _ -> None
          end
    | _ -> None
  in
    match of_jfif, exif_segments bs with
    | None, (start, stop)::_ -> Cpdfexif.resolution bs start stop
    | r, _ -> r
