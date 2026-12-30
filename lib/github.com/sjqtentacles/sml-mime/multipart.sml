(* multipart.sml -- multipart/form-data (RFC 7578) split/build. *)

structure Multipart :> MULTIPART =
struct
  type part = { headers : (string * string) list, body : string }

  exception Invalid of string

  val crlf = "\r\n"

  (* Find the first index >= start where `needle` occurs in `hay`. *)
  fun indexFrom (hay, needle, start) =
    let
      val hl = String.size hay
      val nl = String.size needle
      fun matchesAt i =
        let
          fun loop j =
            if j >= nl then true
            else if String.sub (hay, i + j) = String.sub (needle, j)
            then loop (j + 1)
            else false
        in
          loop 0
        end
      fun scan i =
        if i + nl > hl then NONE
        else if matchesAt i then SOME i
        else scan (i + 1)
    in
      if nl = 0 then SOME start else scan start
    end

  fun lower s = String.map Char.toLower s

  fun trim s =
    Substring.string (Substring.dropr Char.isSpace
                        (Substring.dropl Char.isSpace (Substring.full s)))

  (* Parse a part's header block (text before the blank line) into pairs. A line
     that starts with a space or tab continues the one before it: the line break
     between them is dropped (RFC 5322 2.2.3). *)
  fun parseHeaders headerText =
    let
      val lines = String.fields (fn c => c = #"\n") headerText
      fun clean l =
        if String.size l > 0 andalso String.sub (l, String.size l - 1) = #"\r"
        then String.substring (l, 0, String.size l - 1)
        else l
      fun isFold l =
        String.size l > 0 andalso (String.sub (l, 0) = #" "
                                   orelse String.sub (l, 0) = #"\t")
      (* cur: the pieces of the current line, in reverse. *)
      fun unfold ([], cur, acc) = List.rev (String.concat (List.rev cur) :: acc)
        | unfold (l :: ls, cur, acc) =
            if isFold l then unfold (ls, l :: cur, acc)
            else unfold (ls, [l], String.concat (List.rev cur) :: acc)
      fun parseLine l =
        case CharVector.findi (fn (_, c) => c = #":") l of
            NONE => NONE
          | SOME (i, _) =>
              SOME (trim (String.substring (l, 0, i)),
                    trim (String.extract (l, i + 1, NONE)))
    in
      List.mapPartial parseLine (unfold (List.map clean lines, [], []))
    end

  (* Split a raw part into a `part`. The header block may be empty, in which
     case the part starts with the blank line; and the CRLF of the blank line
     may be the one that belongs to the next delimiter, in which case the part
     has headers and no body. *)
  fun parsePart raw =
    if raw = "" then SOME { headers = [], body = "" }
    else if String.isPrefix crlf raw
    then SOME { headers = [], body = String.extract (raw, 2, NONE) }
    else
      case indexFrom (raw, crlf ^ crlf, 0) of
          SOME i =>
            SOME { headers = parseHeaders (String.substring (raw, 0, i))
                 , body = String.extract (raw, i + 4, NONE) }
        | NONE =>
            if String.isSuffix crlf raw
            then
              case parseHeaders raw of
                  [] => NONE
                | headers => SOME { headers = headers, body = "" }
            else NONE

  datatype delimiter = Open of int   (* index after the delimiter's CRLF *)
                     | Close

  fun split { boundary, body } =
    let
      val dashBoundary = "--" ^ boundary
      val size = String.size body
      fun skipPad i =
        if i < size andalso (String.sub (body, i) = #" "
                             orelse String.sub (body, i) = #"\t")
        then skipPad (i + 1) else i
      fun at (s, i) =
        i + String.size s <= size
        andalso String.substring (body, i, String.size s) = s

      (* What follows a dash-boundary that ends at i, if it is a delimiter. *)
      fun classify i =
        let val j = skipPad i in
          if at (crlf, j) then SOME (Open (j + 2))
          else if at ("--", i)
          then
            let val k = skipPad (i + 2) in
              if k = size orelse at (crlf, k) orelse at ("\n", k)
              then SOME Close else NONE
            end
          else NONE
        end

      (* The first delimiter whose CRLF is at or after pos: (index of that
         CRLF, delimiter). *)
      fun next pos =
        case indexFrom (body, crlf ^ dashBoundary, pos) of
            NONE => NONE
          | SOME i =>
              (case classify (i + 2 + String.size dashBoundary) of
                   SOME d => SOME (i, d)
                 | NONE => next (i + 2))

      (* The opening delimiter may also stand at the very start, or end a
         preamble that has bare LF line ends. *)
      fun openAfter pos =
        case indexFrom (body, "\n" ^ dashBoundary, pos) of
            NONE => NONE
          | SOME i =>
              (case classify (i + 1 + String.size dashBoundary) of
                   NONE => openAfter (i + 1)
                 | SOME Close =>
                     if i > 0 andalso String.sub (body, i - 1) = #"\r"
                     then SOME Close else openAfter (i + 1)
                 | d => d)
      val first =
        case (if at (dashBoundary, 0)
              then classify (String.size dashBoundary) else NONE) of
            SOME d => SOME d
          | NONE => openAfter 0

      fun collect (Close, acc) = SOME (List.rev acc)
        | collect (Open start, acc) =
            (case next start of
                 NONE => NONE
               | SOME (stop, d) =>
                   (case parsePart (String.substring (body, start, stop - start)) of
                        NONE => NONE
                      | SOME p => collect (d, p :: acc)))
    in
      if boundary = "" then NONE
      else case first of NONE => NONE | SOME d => collect (d, [])
    end

  (* RFC 2046 5.1.1: 1*70 bchars, the last one not a space. *)
  fun validBoundary b =
    b <> "" andalso String.size b <= 70
    andalso String.sub (b, String.size b - 1) <> #" "
    andalso CharVector.all
              (fn c => Char.isAlphaNum c orelse Char.contains "'()+_,-./:=? " c) b

  fun validName n =
    n <> "" andalso CharVector.all
                      (fn c => Char.isGraph c andalso c <> #":") n

  fun validValue v =
    let
      val n = String.size v
      fun is (i, c) = i < n andalso String.sub (v, i) = c
      fun go i =
        i >= n orelse
        (case String.sub (v, i) of
             #"\r" => is (i + 1, #"\n")
                      andalso (is (i + 2, #" ") orelse is (i + 2, #"\t"))
                      andalso go (i + 2)
           | #"\n" => false
           | #"\000" => false
           | _ => go (i + 1))
    in go 0 end

  fun build { boundary, parts } =
    let
      val dashBoundary = "--" ^ boundary
      val () = if validBoundary boundary then () else raise Invalid "boundary"
      fun renderHeader (k, v) =
        if not (validName k) then raise Invalid "header name"
        else if not (validValue v) then raise Invalid "header value"
        else k ^ ": " ^ v ^ crlf
      fun renderPart ({ headers, body } : part) =
        (* The CRLF before the body counts: a body may not start with the
           delimiter either. *)
        if Option.isSome (indexFrom (crlf ^ body, crlf ^ dashBoundary, 0))
        then raise Invalid "body contains the boundary"
        else
          dashBoundary ^ crlf ^
          String.concat (List.map renderHeader headers) ^
          crlf ^ body ^ crlf
    in
      String.concat (List.map renderPart parts) ^ dashBoundary ^ "--" ^ crlf
    end

  (* The parameters of a Content-Disposition value, names lowercased. *)
  fun dispositionParams v =
    let
      (* Up to the next ";" outside quotes: (raw text, rest). *)
      fun unquoted (cs, acc) =
        case cs of
            [] => (String.implode (List.rev acc), [])
          | #";" :: rest => (String.implode (List.rev acc), rest)
          | c :: rest => unquoted (rest, c :: acc)
      fun quoted (cs, acc) =
        case cs of
            [] => (String.implode (List.rev acc), [])
          | #"\"" :: rest => (String.implode (List.rev acc), #2 (unquoted (rest, [])))
          | #"\\" :: #"\"" :: rest => quoted (rest, #"\"" :: acc)
          | #"\\" :: #"\\" :: rest => quoted (rest, #"\\" :: acc)
          | c :: rest => quoted (rest, c :: acc)
      fun value cs =
        case cs of
            #"\"" :: rest => quoted (rest, [])
          | c :: rest =>
              if Char.isSpace c then value rest
              else let val (s, rest') = unquoted (cs, []) in (trim s, rest') end
          | [] => ("", [])
      fun params (cs, name, acc) =
        case cs of
            [] => List.rev acc
          | #";" :: rest => params (rest, [], acc)
          | #"=" :: rest =>
              let
                val (s, rest') = value rest
                val n = lower (trim (String.implode (List.rev name)))
              in params (rest', [], (n, s) :: acc) end
          | c :: rest => params (rest, c :: name, acc)
    in
      params (String.explode v, [], [])
    end

  fun dispositionAttr (p : part) attr =
    case List.find (fn (k, _) => lower k = "content-disposition") (#headers p) of
        NONE => NONE
      | SOME (_, v) =>
          Option.map #2 (List.find (fn (n, _) => n = attr) (dispositionParams v))

  fun fieldName p = dispositionAttr p "name"
  fun fileName p = dispositionAttr p "filename"
end
