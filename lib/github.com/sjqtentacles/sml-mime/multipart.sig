(* multipart.sig

   multipart/form-data (RFC 7578) splitting and building. A body is a list of
   parts, each with its own headers and raw content. The boundary is the
   delimiter taken from the Content-Type ("boundary=...").

   This is a pure byte-level codec: no streaming, no temp files. *)

signature MULTIPART =
sig
  type part =
    { headers : (string * string) list   (* part headers, e.g. Content-Disposition *)
    , body : string }

  (* Raised by `build`; the string says what is at fault. *)
  exception Invalid of string

  (* Split a multipart body given the boundary (without the leading "--").
     A delimiter counts only at the start of a line and with nothing but
     spaces and tabs after it; lines end in CRLF. Returns NONE on a malformed
     body: empty boundary, no opening delimiter (so also a body with bare LF
     line ends), no closing delimiter, or a part whose headers are not ended by
     a blank line. Text before the first and after the closing delimiter is
     ignored, and a text before the first may have bare LF line ends. Folded
     header lines are joined. *)
  val split : { boundary : string, body : string } -> part list option

  (* Build a multipart body from parts and a boundary. Returns the body; the
     caller sets Content-Type: multipart/form-data; boundary=<boundary>.
     Raises Invalid if the boundary is not 1-70 RFC 2046 boundary characters or
     ends in a space, if a header name is empty or holds a space, colon or
     control character, if a header value holds a CR or LF that is not a fold
     (CRLF and then a space or tab) or a NUL, or if a part body contains the
     delimiter. *)
  val build : { boundary : string, parts : part list } -> string

  (* Convenience: extract the form field name from a part's
     Content-Disposition header, if present. In a quoted value \" and \\ stand
     for the quote and the backslash; any other backslash is kept, because some
     clients send Windows paths unescaped. *)
  val fieldName : part -> string option
  (* Extract the filename attribute from Content-Disposition, if present. *)
  val fileName  : part -> string option
end
