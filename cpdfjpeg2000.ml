open Pdfutil
open Pdfio
open Cpdferror

let get bs i = if i >= bytes_size bs then error "Bad JPEG2000: data ends early" else bget bs i

let get16 bs i = get bs i * 256 + get bs (i + 1)

let get32 bs i = get16 bs i * 65536 + get16 bs (i + 2)

let get_type bs i = implode (map (fun n -> char_of_int (get bs (i + n))) [0; 1; 2; 3])

(* List the boxes from position i up to the end of the file or superbox, as
   type, start of contents, and end. Stop at any malformed box. *)
let rec boxes bs i stop =
  if i + 8 > stop then [] else
    let header, length =
      match get32 bs i with
      | 0 -> 8, stop - i (* Extends to end *)
      | 1 when i + 16 > stop -> 16, 0
      | 1 -> 16, if get32 bs (i + 8) <> 0 then stop - i else get32 bs (i + 12) (* 64 bit length *)
      | n -> 8, n
    in
      if length < header then [] else
        let next = min stop (i + length) in
          (get_type bs (i + 4), i + header, next) :: boxes bs next stop

(* All the boxes of the given type within the given list of boxes *)
let boxes_in bs name l =
  flatten (map (fun (n, start, stop) -> if n = name then boxes bs start stop else []) l)

let find_box name l =
  option_map (fun (n, start, stop) -> if n = name then Some (start, stop) else None) l

(* Return the width and height of a JPEG2000 (.jp2 or .jpx) image. We look for
   the image header box within the JP2 header box. If there isn't one, we use the
   SIZ marker segment which begins the codestream. *)
let jpeg2000_dimensions bs =
  let size = bytes_size bs in
  let is_codestream i = i + 4 <= size && get16 bs i = 0xFF4F && get16 bs (i + 2) = 0xFF51 in
  let codestream_dimensions i =
    if not (is_codestream i) then error "Bad JPEG2000: bad codestream" else
      (get32 bs (i + 8) - get32 bs (i + 16), get32 bs (i + 12) - get32 bs (i + 20))
  in
    (* PDF requires the JP2 or JPX file format. *)
    if is_codestream 0 then error "Raw JPEG2000 codestream not supported: convert to .jp2 first" else
    if size < 12 || get32 bs 0 <> 12 || get_type bs 4 <> "jP  " || get32 bs 8 <> 0x0d0a870a then error "bad JPEG2000 header" else
      let top = boxes bs 0 size in
      let w, h =
        match find_box "ihdr" (boxes_in bs "jp2h" top), find_box "jp2c" top with
        | (i, _)::_, _ -> (get32 bs (i + 4), get32 bs i)
        | _, (i, _)::_ -> codestream_dimensions i
        | _ -> error "could not determine JPEG2000 dimensions"
      in
        if w <= 0 || h <= 0 then error "JPEG2000 has zero width or height" else (w, h)

(* Prefer the resolution at which the image was captured to that at which it is
   suggested it be displayed. Each is two fractions and two exponents, vertical
   before horizontal, in pixels per metre. *)
let jpeg2000_resolution bs =
  let resolution i =
    let value n exponent =
      let e = get bs (i + exponent) in
        float_of_int (get16 bs (i + n)) /. float_of_int (get16 bs (i + n + 2))
        *. (10. ** float_of_int (if e > 127 then e - 256 else e)) *. 0.0254
    in
      (value 4 9, value 0 8)
  in
    try
      let res = boxes_in bs "res " (boxes_in bs "jp2h" (boxes bs 0 (bytes_size bs))) in
        match find_box "resc" res, find_box "resd" res with
        | (i, _)::_, _ | [], (i, _)::_ -> Some (resolution i)
        | _ -> None
    with
      _ -> None
