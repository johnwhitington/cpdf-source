(** The predefined CMaps of ISO 32000 (Table 118), from Adobe's cmap-resources.
    Copyright 1990-2023 Adobe, under the BSD 3-clause licence reproduced in
    cpdfcmapdata.ml and compressor/cmaps/LICENSE.md. *)

(** The CMap files, compressed, by name (without leading slash). *)
val cmaps : (string * string) list

(** Find a predefined CMap by name (without leading slash), returning the text
    of the CMap file. Decompressed on demand and memoised. *)
val find : string -> string option
