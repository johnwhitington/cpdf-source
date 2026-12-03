(* C-Style strftime *)
open Pdfutil

type t =
  {_tm_sec : int;
   _tm_min : int;
   _tm_hour : int;
   _tm_mday : int;
   _tm_mon : int;
   _tm_year : int;
   _tm_wday : int;
   _tm_yday : int;
   _tm_isdst : bool}

let dummy =
  {_tm_sec = 0;
   _tm_min = 0;
   _tm_hour = 0;
   _tm_mday = 1;
   _tm_mon = 0;
   _tm_year = 100;
   _tm_wday = 0;
   _tm_yday = 0;
   _tm_isdst = false}

let strf_A t =
  match t._tm_wday with
  | 0 -> "Sunday" | 1 -> "Monday" | 2 -> "Tuesday"
  | 3 -> "Wednesday" | 4 -> "Thursday" | 5 -> "Friday"
  | 6 -> "Saturday"
  | _ -> "strf_AFail"

let strf_a t =
  String.sub (strf_A t) 0 3

let strf_B t =
  match t._tm_mon with
  | 0 -> "January" | 1 -> "February" | 2 -> "March" | 3 -> "April"
  | 4 -> "May" | 5 -> "June" | 6 -> "July" | 7 -> "August"
  | 8 -> "September" | 9 -> "October" | 10 -> "November"
  | 11 -> "December" | _ -> "strf_Bfail"

let strf_b t =
  String.sub (strf_B t) 0 3

let strf_d t =
  let s = string_of_int t._tm_mday in 
    if String.length s = 1 then "0" ^ s else s

let strf_e t =
  let s = string_of_int t._tm_mday in
    if String.length s = 1 then " " ^ s else s

let strf_H t =
  let s = string_of_int t._tm_hour in
    if String.length s = 1 then "0" ^ s else s

let strf_I t =
  let h = t._tm_hour mod 12 in
  let s = string_of_int (if h = 0 then 12 else h) in
    if String.length s = 1 then "0" ^ s else s

let strf_j t =
  let s = string_of_int (t._tm_yday + 1) in
    match String.length s with
    | 1 -> "00" ^ s
    | 2 -> "0" ^ s
    | _ -> s

let strf_m t =
  let s = string_of_int (t._tm_mon + 1) in
    if String.length s = 1 then "0" ^ s else s

let strf_M t =
  let s = string_of_int t._tm_min in
    if String.length s = 1 then "0" ^ s else s

let strf_p t =
  if t._tm_hour >= 12 then "p.m" else "a.m"

let strf_S t =
  let s = string_of_int t._tm_sec in
    if String.length s = 1 then "0" ^ s else s

let strf_T t =
  strf_H t ^ ":" ^ strf_M t ^ ":" ^ strf_S t

let strf_u t =
  match t._tm_wday with
  | 0 -> "7"
  | n -> string_of_int n

let strf_w t =
  string_of_int t._tm_wday

let strf_Y t =
  string_of_int (t._tm_year + 1900)

let strf_percent _ = "%"

let strftime_pairs =
  ['a', strf_a; 'A', strf_A; 'b', strf_b; 'B', strf_B;
   'd', strf_d; 'e', strf_e; 'H', strf_H;
   'I', strf_I; 'j', strf_j; 'm', strf_m; 'M', strf_M;
   'p', strf_p; 'S', strf_S; 'T', strf_T; 'u', strf_u;
   'w', strf_w; 'Y', strf_Y; '%', strf_percent]

let contents_of_file filename =
  let ch = open_in_bin filename in
  let s = really_input_string ch (in_channel_length ch) in
    close_in ch;
    s

(* Platform-independent current time and date with no Unix module *)
let utf8_of_utf16le s =
  implode (drop_evens (tl (tl (explode s))))

let year_day d m y =
  let n1 = 275 * m / 9 in
  let n2 = (m + 9) / 12 in
  let n3 = 1 + (y - 4 * (y / 4) + 2) / 3 in
    n1 - n2 * n3 + d - 30

let current_time () =
  let d = Unix.localtime (Unix.time ()) in
    {_tm_sec = d.tm_sec;
     _tm_min = d.tm_min;
     _tm_hour = d.tm_hour;
     _tm_mday = d.tm_mday;
     _tm_mon = d.tm_mon;
     _tm_year = d.tm_year;
     _tm_wday = d.tm_wday;
     _tm_yday = d.tm_yday;
     _tm_isdst = d.tm_isdst}

let strftime ?time ?(specials = []) text =
  let time =
    match time with None -> current_time () | Some t -> t
  in
    (* Single left-to-right pass, so that %% is an escape and substituted
       text is never itself re-processed. Specials are tried first, longest
       first, so e.g. %PageDiv2 beats %Page and %Bates beats %B. Unknown codes
       are left alone. *)
    let specials =
      List.stable_sort
        (fun (a, _) (b, _) -> compare (String.length b) (String.length a))
        specials
    in
    let b = Buffer.create (String.length text) in
    let l = String.length text in
    let starts_with_at i s =
      let ls = String.length s in
        ls > 0 && i + ls <= l && String.sub text i ls = s
    in
    let rec loop i =
      if i < l then
        if text.[i] = '%' && i + 1 < l then
          match List.find_opt (fun (s, _) -> starts_with_at i s) specials with
          | Some (s, f) -> Buffer.add_string b (f ()); loop (i + String.length s)
          | None ->
              match List.assoc_opt text.[i + 1] strftime_pairs with
              | Some f -> Buffer.add_string b (f time); loop (i + 2)
              | None -> Buffer.add_char b '%'; loop (i + 1)
        else
          (Buffer.add_char b text.[i]; loop (i + 1))
    in
      loop 0;
      Buffer.contents b
