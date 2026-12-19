(** SASLprep, for AES256 passwords *)

(** ISO 32000-2 requires passwords for AES256 encryption (revisions 5 and 6)
to be processed with SASLprep (RFC 4013) before use. CamlPDF does not do this,
so passwords for such files must be prepared here before CamlPDF is given
them. Passwords for other encryption methods must not be. *)

(** Why [saslprep] refused a string. *)
type error = InvalidUTF8 | Prohibited

(** SASLprep: map, normalise to NFKC, then check for prohibited characters and
bidirectional text. The result is UTF-8. A string which is not UTF-8, which has
a prohibited character (such as a control character or an unassigned
codepoint), or which breaks the bidirectional rules is refused. A string of
printable ASCII is returned unchanged. Uses PostgreSQL's implementation. *)
val saslprep : string -> (string, error) result

(** True if [saslprep] might change or refuse the password: that is, it is not
all printable ASCII. *)
val needs_saslprep : string -> bool

(** Prepare a password for an AES256-encrypted document with [saslprep].
A password it refuses cannot be right, so this raises
[Cpdferror.SoftError]. *)
val prepare : string -> string

(** Does this document use AES256 encryption? Looks at its encryption
dictionary or, if it has been decrypted, the encryption it had. *)
val is_aes256 : Pdf.t -> bool

(** [prepare_for_pdf pdf password] prepares a password with [prepare] if
[pdf] uses AES256 encryption, and otherwise returns it unchanged. *)
val prepare_for_pdf : Pdf.t -> string -> string

(** Does the document in this input use AES256 encryption? Found by a lazy read
without passwords. The input must not be used again: give a fresh one. False if
the read fails. *)
val input_is_aes256 : ?revision:int -> Pdfio.input -> bool

(** The same, for a channel, which is returned to its position afterwards. *)
val channel_is_aes256 : ?revision:int -> in_channel -> bool

(** The same, for a file. *)
val file_is_aes256 : ?revision:int -> string -> bool

(** [prepare_for_read is_aes256 user_pw owner_pw] prepares the passwords to be
given to [Pdfread] with [prepare], if [is_aes256 ()] is true. It is called
only if a password needs it (see [needs_saslprep]), so that a file need not be
looked at for printable ASCII passwords. *)
val prepare_for_read :
  (unit -> bool) -> string option -> string option -> string option * string option
