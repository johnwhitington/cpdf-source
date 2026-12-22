open Pdfutil
open Pdfio
open Cpdferror

(* Return the width and height of a JPEG2000 (.jp2 or .jpx) image. We walk the
   boxes to find the image header box within the JP2 header box. If there isn't
   one, we use the SIZ marker segment which begins the codestream. *)
let jpeg2000_dimensions bs =
  let size = bytes_size bs in
  let get i = if i >= size then error "JPEG2000 dimensions not found: data ends early" else bget bs i in
  let get16 i = get i * 256 + get (i + 1) in
  let get32 i = get16 i * 65536 + get16 (i + 2) in
  let get_type i = implode (map (fun n -> char_of_int (get (i + n))) [0; 1; 2; 3]) in
  let is_codestream i = i + 4 <= size && get16 i = 0xFF4F && get16 (i + 2) = 0xFF51 in
  let codestream_dimensions i =
    if not (is_codestream i) then error "JPEG2000 dimensions not found: bad codestream" else
      (get32 (i + 8) - get32 (i + 16), get32 (i + 12) - get32 (i + 20))
  in
  (* Look at boxes from position i up to the end of the file or superbox. *)
  let rec find i stop =
    if i + 8 > stop then None else
      let header, length =
        match get32 i with
        | 0 -> 8, stop - i (* Extends to end *)
        | 1 -> 16, if get32 (i + 8) <> 0 then stop - i else get32 (i + 12) (* 64 bit length *)
        | n -> 8, n
      in
        if length < header then error "JPEG2000 dimensions not found: bad box length" else
        let contents = i + header in
        let next = min stop (i + length) in
          match get_type (i + 4) with
          | "ihdr" -> Some (get32 (contents + 4), get32 contents)
          | "jp2h" ->
              begin match find contents next with
              | None -> find next stop
              | dimensions -> dimensions
              end
          | "jp2c" -> Some (codestream_dimensions contents)
          | _ -> find next stop
  in
    (* PDF requires the JP2 or JPX file format. *)
    if is_codestream 0 then error "Raw JPEG2000 codestream not supported: convert to .jp2 first" else
    if size < 12 || get32 0 <> 12 || get_type 4 <> "jP  " || get32 8 <> 0x0d0a870a then error "bad JPEG2000 header" else
      match find 0 size with
      | None -> error "could not determine JPEG2000 dimensions"
      | Some (w, h) when w <= 0 || h <= 0 -> error "JPEG2000 has zero width or height"
      | Some dimensions -> dimensions
