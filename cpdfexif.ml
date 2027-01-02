open Pdfutil
open Pdfio

(* Exif data is a TIFF file: we need only its first directory. Call f with a
   function to find a tag there, giving its type and the position of its value
   field, and functions to read 16 and 32 bit numbers. Positions run from start
   up to stop. If the data is malformed, or f fails, return the default. *)
let read bs start stop default f =
  let get i = if i < start || i >= stop || i >= bytes_size bs then raise Exit else bget bs i in
  let read_directory () =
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
    let rec find tag n =
      if n = entries then None else
        let entry = directory + 2 + n * 12 in
          if get16 entry = tag then Some (get16 (entry + 2), entry + 8) else find tag (n + 1)
    in
      f (fun tag -> find tag 0) get16 get32
  in
    try read_directory () with _ -> default

let orientation bs start stop =
  read bs start stop 1
    (fun find get16 _ ->
       match find 0x0112 with
       | Some (3, i) when get16 i >= 1 && get16 i <= 8 -> get16 i
       | _ -> 1)

let resolution bs start stop =
  read bs start stop None
    (fun find get16 get32 ->
       (* The value field gives the offset of a pair of 32 bit numbers. *)
       let rational tag =
         match find tag with
         | Some (5, i) ->
             let i = start + get32 i in
               float_of_int (get32 i) /. float_of_int (get32 (i + 4))
         | _ -> raise Exit
       in
       let scale =
         match find 0x0128 with
         | None -> 1. (* The default is inches *)
         | Some (3, i) when get16 i = 2 -> 1.
         | Some (3, i) when get16 i = 3 -> 2.54
         | _ -> raise Exit
       in
         Some (rational 0x011A *. scale, rational 0x011B *. scale))
