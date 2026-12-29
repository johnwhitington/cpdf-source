open Pdfutil

(* Colour spaces may be objects in their own right, or be written directly inside
   others, such as resource dictionaries, so we look inside each object. We list
   each name once, leaving out /None, which paints nothing, and the process
   colorants of DeviceN spaces. *)
let list_spot_colours pdf =
  let seen = Hashtbl.create 16 in
  let found ~ignore x =
    match Pdf.direct pdf x with
    | Pdf.Name col when not (mem col ignore) && not (Hashtbl.mem seen col) ->
        Hashtbl.add seen col ();
        Printf.printf "%s\n" col
    | _ -> ()
  in
  let rec search = function
    | Pdf.Array (Pdf.Name "/Separation"::x::rest) ->
        found ~ignore:["/None"] x;
        iter search rest
    | Pdf.Array (Pdf.Name "/DeviceN"::names::rest) ->
        begin match Pdf.direct pdf names with
        | Pdf.Array names -> iter (found ~ignore:["/None"; "/Cyan"; "/Magenta"; "/Yellow"; "/Black"]) names
        | _ -> ()
        end;
        iter search rest
    | Pdf.Array a -> iter search a
    | Pdf.Dictionary d -> iter (fun (_, x) -> search x) d
    | Pdf.Stream {contents = (dict, _)} -> search dict
    | _ -> ()
  in
    Pdf.objiter (fun _ obj -> search obj) pdf

(* Remove a spot colour by editing colour space objects alone. Page content and
   image data are not altered.

   In a Separation space, we rename the colorant to /None, which paints nothing.
   Not every viewer honours /None, so we also fix the tint transform at the
   value it has for a tint of zero, that is to say no ink. Such viewers then show
   nothing if the object overprints, or knock out what is beneath if not.

   In a DeviceN space with other colorants, we rename just the one component to
   /None, and make the tint transform ignore it. The attributes dictionary, which
   may also name the colorant, is optional, so we drop it. *)

let failed s = raise (Pdf.PDFError ("remove_spot_colour: " ^ s))

(* A tint transform which has, everywhere, the value of the given one at zero. *)
let constant_tint pdf ninputs tint =
  let zero = Pdffun.eval_function (Pdffun.parse_function pdf tint) (many 0. ninputs) in
  let c = Pdf.Array (map (fun x -> Pdf.Real x) zero) in
    Pdf.Dictionary
      [("/FunctionType", Pdf.Integer 2);
       ("/Domain", Pdf.Array [Pdf.Real 0.; Pdf.Real 1.]);
       ("/C0", c); ("/C1", c); ("/N", Pdf.Integer 1)]

(* Make a tint transform of n inputs behave as if input i (from 0) were always
   zero. The function may be shared, so we make a new one. *)
let ignore_input pdf n i tint =
  let tint = Pdf.direct pdf tint in
    match Pdf.lookup_direct pdf "/FunctionType" tint, tint with
    | Some (Pdf.Integer 0), Pdf.Stream {contents = (dict, data)} ->
        (* Encode the whole of the input's domain to its first sample. *)
        let encode =
          match Pdf.lookup_direct pdf "/Encode" dict, Pdf.lookup_direct pdf "/Size" dict with
          | Some (Pdf.Array e), _ -> map (Pdf.getnum pdf) e
          | _, Some (Pdf.Array sizes) -> flatten (map (fun s -> [0.; Pdf.getnum pdf s -. 1.]) sizes)
          | _ -> failed "bad sampled function"
        in
          if length encode <> n * 2 then failed "bad /Encode in sampled function";
          let first = List.nth encode (i * 2) in
          let encode = map2 (fun k e -> Pdf.Real (if k = i * 2 + 1 then first else e)) (indx0 encode) encode in
            Pdf.Indirect (Pdf.addobj pdf (Pdf.Stream {contents = (Pdf.add_dict_entry dict "/Encode" (Pdf.Array encode), data)}))
    | Some (Pdf.Integer 4), Pdf.Stream {contents = original} ->
        (* Replace the input on the stack with zero before the program begins. *)
        let stream = Pdf.Stream {contents = original} in
          Pdfcodec.decode_pdfstream pdf stream;
          begin match stream with
          | Pdf.Stream {contents = (dict, Pdf.Got bytes)} ->
              let program = Pdfio.string_of_bytes bytes in
              let brace = try String.index program '{' with Not_found -> failed "bad calculator function" in
              let depth = n - i in
              let prefix =
                if depth = 1 then " pop 0 " else Printf.sprintf " %i -1 roll pop 0 %i 1 roll " depth depth
              in
              let program =
                String.sub program 0 (brace + 1) ^ prefix ^ String.sub program (brace + 1) (String.length program - brace - 1)
              in
                Pdf.Indirect
                  (Pdf.addobj pdf
                    (Pdf.Stream
                      {contents =
                        (Pdf.add_dict_entry dict "/Length" (Pdf.Integer (String.length program)),
                         Pdf.Got (Pdfio.bytes_of_string program))}))
          | _ -> failed "could not decode calculator function"
          end
    | _ -> failed "unsupported tint transform in DeviceN colour space"

let remove_spot_colour pdf name =
  let none = Pdf.Name "/None" in
  let is_spot x = Pdf.direct pdf x = Pdf.Name name in
  let spot_in names =
    match Pdf.direct pdf names with
    | Pdf.Array names -> List.exists is_spot names
    | _ -> false
  in
  let rec contains = function
    | Pdf.Array (Pdf.Name "/Separation"::x::_) when is_spot x -> true
    | Pdf.Array (Pdf.Name "/DeviceN"::names::_) when spot_in names -> true
    | Pdf.Array a -> List.exists contains a
    | Pdf.Dictionary d -> List.exists (fun (_, x) -> contains x) d
    | Pdf.Stream {contents = (dict, _)} -> contains dict
    | _ -> false
  in
  let rec process = function
    | Pdf.Array [Pdf.Name "/Separation"; x; alternate; tint] when is_spot x ->
        Pdf.Array [Pdf.Name "/Separation"; none; alternate; constant_tint pdf 1 tint]
    | Pdf.Array (Pdf.Name "/DeviceN"::names::alternate::tint::_) when spot_in names ->
        let names = match Pdf.direct pdf names with Pdf.Array names -> names | _ -> [] in
        let n = length names in
        let names' = map (fun x -> if is_spot x then none else x) names in
        let tint =
          if n = 1 then constant_tint pdf 1 tint else
            List.fold_left2
              (fun tint i x -> if is_spot x then ignore_input pdf n i tint else tint)
              tint
              (indx0 names)
              names
        in
          Pdf.Array [Pdf.Name "/DeviceN"; Pdf.Array names'; alternate; tint]
    | Pdf.Array a -> Pdf.Array (map process a)
    | Pdf.Dictionary d -> Pdf.Dictionary (map (fun (k, v) -> (k, process v)) d)
    | Pdf.Stream ({contents = (dict, data)} as r) as stream -> r := (process dict, data); stream
    | x -> x
  in
  (* Find the objects first, since we may add new ones when processing. *)
  let objnums = ref [] in
    Pdf.objiter (fun n obj -> if contains obj then objnums =| n) pdf;
    iter (fun n -> Pdf.addobj_given_num pdf (n, process (Pdf.lookup_obj pdf n))) !objnums;
    !objnums <> []
