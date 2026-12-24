(** C-style strftime *)

(** Supports the following format specifiers:
    %a %A %b %B %d %e %H %I %j %m %M %p %S %T %u %w %Y %% *)

(** Our version of Unix's tm, so Unix not required *)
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

(** Get the time now, in the local time zone *)
val current_time : unit -> t

(** Get the time now, in UTC *)
val current_time_utc : unit -> t

(** A dummy time value *)
val dummy : t

(** Strftime. If time omitted, the current time is used. [specials] is a list
    of extra codes (each including its leading %) and functions giving their
    replacement text. They are expanded in the same single pass as the date
    codes, taking priority over them, so replacement text is never itself
    expanded. *)
val strftime : ?time:t -> ?specials:(string * (unit -> string)) list -> string -> string
