(* mediatype.sig

   RFC 9110 media types: a type/subtype plus case-insensitive parameters,
   e.g. "text/html; charset=utf-8". Parsing is lenient about surrounding
   whitespace; formatting is canonical (lowercased type/subtype and
   parameter names, params in given order). *)

signature MEDIA_TYPE =
sig
  type media_type =
    { typ : string          (* lowercased, e.g. "text" *)
    , subtype : string      (* lowercased, e.g. "html" *)
    , params : (string * string) list }  (* attribute lowercased, value as-is *)

  (* Raised by `format` on a value that cannot be written as a media type; the
     string says which field is at fault. *)
  exception Invalid of string

  val parse  : string -> media_type option
  (* Raises Invalid if the type, the subtype or a parameter name is not an
     RFC 9110 token, or if a parameter value holds a control character other
     than tab (CR and LF would start a new header line). *)
  val format : media_type -> string

  (* Case-insensitive parameter lookup. *)
  val param  : media_type -> string -> string option
  (* "type/subtype" without parameters. *)
  val essence : media_type -> string
end
