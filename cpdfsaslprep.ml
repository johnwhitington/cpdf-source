(* SASLprep, for AES256 passwords. The C code is PostgreSQL's: see
postgres_fe.h *)
external saslprep_c : string -> int * string = "cpdf_caml_saslprep"

type error = InvalidUTF8 | Prohibited

(* PostgreSQL returns a string of only ASCII unchanged, but SASLprep
prohibits the ASCII control characters (RFC 3454, C.2.1), so we refuse them
here. In UTF-8, these bytes appear only as those characters. This also keeps
null bytes from the C code, which takes a null-terminated string. *)
let saslprep s =
  if String.exists (fun c -> c < '\032' || c = '\127') s then Error Prohibited else
    match saslprep_c s with
    | (0, prepared) -> Ok prepared
    | (1, _) -> Error InvalidUTF8
    | _ -> Error Prohibited

let needs_saslprep s =
  String.exists (fun c -> c < '\032' || c > '\126') s

let prepare pw =
  match saslprep pw with
  | Ok s -> s
  | Error InvalidUTF8 ->
      Cpdferror.error "Password is not UTF-8"
  | Error Prohibited ->
      Cpdferror.error
        "Password cannot be used with AES256 encryption: it has characters \
         which SASLprep prohibits, such as control characters or unassigned \
         codepoints, or mixes left-to-right and right-to-left text"

let is_aes256 pdf =
  let aesv3 = function Pdfcryptprimitives.AESV3 _ -> true | _ -> false in
    if Pdfcrypt.is_encrypted pdf then
      match Pdfcrypt.get_encryption_values pdf with
      | (crypt_type, _, _, _, _, _, _) -> aesv3 crypt_type
      | exception _ -> false
    else
      match pdf.Pdf.saved_encryption with
      | Some {Pdf.from_get_encryption_values = (crypt_type, _, _, _, _, _, _)} -> aesv3 crypt_type
      | None -> false

let prepare_for_pdf pdf pw =
  if needs_saslprep pw && is_aes256 pdf then prepare pw else pw

(* Pdfread may call set_offset on the input it reads, which cannot be undone,
so we must be given an input of our own. *)
let input_is_aes256 ?revision i =
  try is_aes256 (Pdfread.pdf_of_input_lazy ?revision None None i) with _ -> false

let channel_is_aes256 ?revision ch =
  let pos = pos_in ch in
    let r = input_is_aes256 ?revision (Pdfio.input_of_channel ch) in
      seek_in ch pos;
      r

let file_is_aes256 ?revision filename =
  match open_in_bin filename with
  | exception Sys_error _ -> false
  | ch ->
      Fun.protect
        ~finally:(fun () -> close_in ch)
        (fun () -> channel_is_aes256 ?revision ch)

let prepare_for_read is_aes256 user_pw owner_pw =
  let needs = function Some pw -> needs_saslprep pw | None -> false in
    if (needs user_pw || needs owner_pw) && is_aes256 ()
      then (Option.map prepare user_pw, Option.map prepare owner_pw)
      else (user_pw, owner_pw)
