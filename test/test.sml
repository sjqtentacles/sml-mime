(* Tests for sml-mime. *)

structure MimeTests =
struct
  open Harness

  fun run () =
    let
      val () = section "media-type parse"
      val mt = valOf (MediaType.parse "text/html; charset=utf-8")
      val () = checkString "type" ("text", #typ mt)
      val () = checkString "subtype" ("html", #subtype mt)
      val () = checkString "essence" ("text/html", MediaType.essence mt)
      val () = checkBool "param" (true, MediaType.param mt "charset" = SOME "utf-8")
      val () = checkBool "param case-insensitive" (true, MediaType.param mt "CharSet" = SOME "utf-8")
      val () = checkBool "missing param" (true, MediaType.param mt "boundary" = NONE)

      val () = section "media-type lowercasing & whitespace"
      val mt2 = valOf (MediaType.parse "  Application/JSON  ")
      val () = checkString "lower type" ("application", #typ mt2)
      val () = checkString "lower subtype" ("json", #subtype mt2)

      val () = section "media-type quoted params"
      val mt3 = valOf (MediaType.parse "multipart/form-data; boundary=\"a;b=c\"")
      val () = checkBool "quoted boundary" (true, MediaType.param mt3 "boundary" = SOME "a;b=c")

      val () = section "media-type format round-trips"
      val () = checkString "format simple"
                 ("text/html; charset=utf-8", MediaType.format mt)
      val () = checkString "format quotes when needed"
                 ("multipart/form-data; boundary=\"a;b=c\"", MediaType.format mt3)

      val () = section "media-type invalid"
      val () = checkBool "no slash" (true, MediaType.parse "texthtml" = NONE)
      val () = checkBool "empty subtype" (true, MediaType.parse "text/" = NONE)

      val () = section "mime table"
      val () = checkBool "html" (true, MimeTable.byExtension "html" = SOME "text/html; charset=utf-8")
      val () = checkBool "HTML upper" (true, MimeTable.byExtension "HTML" = SOME "text/html; charset=utf-8")
      val () = checkBool "png" (true, MimeTable.byExtension "png" = SOME "image/png")
      val () = checkBool "unknown" (true, MimeTable.byExtension "xyz" = NONE)
      val () = checkBool "byFilename" (true, MimeTable.byFilename "a/b/index.html" = SOME "text/html; charset=utf-8")
      val () = checkBool "byFilename no ext" (true, MimeTable.byFilename "README" = NONE)
      val () = checkString "default" ("application/octet-stream", MimeTable.default)

      val () = section "multipart split"
      val boundary = "----WebKitFormBoundary7MA4YWxkTrZu0gW"
      val body =
        "--" ^ boundary ^ "\r\n" ^
        "Content-Disposition: form-data; name=\"field1\"\r\n\r\n" ^
        "value1\r\n" ^
        "--" ^ boundary ^ "\r\n" ^
        "Content-Disposition: form-data; name=\"file\"; filename=\"a.txt\"\r\n" ^
        "Content-Type: text/plain\r\n\r\n" ^
        "file contents\r\n" ^
        "--" ^ boundary ^ "--\r\n"
      val parts = valOf (Multipart.split { boundary = boundary, body = body })
      val () = checkInt "two parts" (2, List.length parts)
      val p1 = List.nth (parts, 0)
      val p2 = List.nth (parts, 1)
      val () = checkString "part1 body" ("value1", #body p1)
      val () = checkBool "part1 name" (true, Multipart.fieldName p1 = SOME "field1")
      val () = checkString "part2 body" ("file contents", #body p2)
      val () = checkBool "part2 name" (true, Multipart.fieldName p2 = SOME "file")
      val () = checkBool "part2 filename" (true, Multipart.fileName p2 = SOME "a.txt")

      val () = section "multipart build round-trip"
      val built =
        Multipart.build
          { boundary = boundary
          , parts =
              [ { headers = [("Content-Disposition", "form-data; name=\"x\"")]
                , body = "1" }
              , { headers = [("Content-Disposition", "form-data; name=\"y\"")]
                , body = "two" } ] }
      val reparsed = valOf (Multipart.split { boundary = boundary, body = built })
      val () = checkInt "round-trip count" (2, List.length reparsed)
      val () = checkBool "round-trip name x"
                 (true, Multipart.fieldName (List.nth (reparsed, 0)) = SOME "x")
      val () = checkString "round-trip body two"
                 ("two", #body (List.nth (reparsed, 1)))

      val () = section "multipart edge cases"
      val () = checkBool "empty boundary rejected"
                 (true, Multipart.split { boundary = "", body = "x" } = NONE)

      val b = "b"
      fun split s = Multipart.split { boundary = b, body = s }
      fun build ps = Multipart.build { boundary = b, parts = ps }
      fun roundTrips name ps =
        checkBool name (true, split (build ps) = SOME ps)
      val hv = [("H", "v")]

      val () = section "multipart parts without headers or body"
      val () = roundTrips "no headers" [{ headers = [], body = "x" }]
      val () = roundTrips "no headers, blank line in body"
                 [{ headers = [], body = "p1\r\n\r\np2" }]
      val () = roundTrips "no headers, body starts with a blank line"
                 [{ headers = [], body = "\r\n\r\nx" }]
      val () = roundTrips "no headers, empty body" [{ headers = [], body = "" }]
      val () = roundTrips "headers, empty body" [{ headers = hv, body = "" }]
      val () = roundTrips "no parts" []
      val () = roundTrips "all byte values"
                 [ { headers = hv, body = CharVector.tabulate (256, Char.chr) }
                 , { headers = [], body = "\r\n--" } ]
      val () = checkBool "blank line shared with the delimiter"
                 (true, split "--b\r\nH: v\r\n\r\n--b--\r\n"
                        = SOME [{ headers = hv, body = "" }])

      val () = section "Content-Disposition parameters"
      fun disp v = { headers = [("content-DISPOSITION", v)], body = "" }
      fun name v = Multipart.fieldName (disp v)
      fun file v = Multipart.fileName (disp v)
      val () = checkBool "name after filename"
                 (true, name "form-data; filename=\"a.txt\"; name=\"f\"" = SOME "f")
      val () = checkBool "filename only: no name"
                 (true, name "form-data; filename=\"a.txt\"" = NONE)
      val () = checkBool "escaped quote"
                 (true, name "form-data; name=\"a\\\"b\"" = SOME "a\"b")
      val () = checkBool "escaped backslash"
                 (true, name "form-data; name=\"a\\\\\"; filename=\"f\"" = SOME "a\\")
      val () = checkBool "Windows path kept"
                 (true, file "form-data; filename=\"C:\\dir\\a.txt\""
                        = SOME "C:\\dir\\a.txt")
      val () = checkBool "attribute text inside a quoted value"
                 (true, file "form-data; name=\"filename=x\"" = NONE)
      val () = checkBool "semicolon inside a quoted value"
                 (true, file "form-data; name=\"a; filename=x\"; filename=y" = SOME "y")
      val () = checkBool "unquoted, spaced, upper case"
                 (true, name "form-data; NAME = f ; filename=g" = SOME "f")
      val () = checkBool "first duplicate wins"
                 (true, name "form-data; name=a; name=b" = SOME "a")
      val () = checkBool "filename* is another parameter"
                 (true, file "form-data; filename*=UTF-8''x" = NONE)

      val () = section "multipart malformed bodies"
      fun rejected n s = checkBool n (true, split s = NONE)
      val () = rejected "no delimiter" "garbage"
      val () = rejected "empty body" ""
      val () = rejected "truncated part" "--b\r\nH: v\r\n\r\ndata"
      val () = rejected "truncated second part"
                 "--b\r\nH: v\r\n\r\ndata\r\n--b\r\nH: v\r\n\r\nda"
      val () = rejected "truncated after a delimiter" "--b\r\nH: v\r\n\r\ndata\r\n--b"
      val () = rejected "bare LF" "--b\nH: v\n\ndata\n--b--\n"
      val () = rejected "headers not ended" "--b\r\nH: v\r\n--b--\r\n"

      val () = section "multipart delimiter lines"
      fun one n (s, body) =
        checkBool n (true, split s = SOME [{ headers = hv, body = body }])
      val () = one "boundary text inside a preamble line"
                 ("intro --b here\r\n--b\r\nH: v\r\n\r\nbody\r\n--b--\r\n", "body")
      val () = one "preamble and epilogue"
                 ("pre\r\n--b\r\nH: v\r\n\r\nbody\r\n--b--\r\nepi\r\n--b\r\n", "body")
      val () = one "longer line that starts like the delimiter"
                 ("--b\r\nH: v\r\n\r\none\r\n--bcd\r\ntwo\r\n--b--\r\n",
                  "one\r\n--bcd\r\ntwo")
      val () = one "longer line that starts like the closing delimiter"
                 ("--b\r\nH: v\r\n\r\none\r\n--b--x\r\n--b--", "one\r\n--b--x")
      val () = one "padding after delimiters"
                 ("--b \t\r\nH: v\r\n\r\nbody\r\n--b-- \r\n", "body")

      val () = one "preamble with bare LF line ends"
                 ("pre\n\n--b\r\nH: v\r\n\r\nbody\r\n--b--\r\n", "body")
      val () = checkBool "no part is lost after a bare LF preamble"
                 (true, split "pre\n--b\r\nH: v\r\n\r\nx\r\n--b\r\n\r\ny\r\n--b--"
                        = SOME [ { headers = hv, body = "x" }
                               , { headers = [], body = "y" } ])
      val () = rejected "closing delimiter after a bare LF only" "pre\n--b--\n"
      val () = one "bare LF before the boundary inside a body"
                 ("--b\r\nH: v\r\n\r\none\n--b\r\ntwo\r\n--b--", "one\n--b\r\ntwo")

      val () = section "folded part headers"
      fun headersOf s =
        case split ("--b\r\n" ^ s ^ "\r\n\r\nx\r\n--b--") of
            SOME [{ headers, body = "x" }] => headers
          | _ => []
      val folded = headersOf
        "Content-Disposition: form-data;\r\n name=\"f\";\r\n\tfilename=\"g: h\"\r\nH: v"
      val () = checkBool "continuation lines are joined"
                 (true, folded = [ ("Content-Disposition",
                                    "form-data; name=\"f\";\tfilename=\"g: h\"")
                                 , ("H", "v") ])
      val () = checkBool "parameters on continuation lines are found"
                 (true, List.map (fn p => (Multipart.fieldName p, Multipart.fileName p))
                          [{ headers = folded, body = "" }]
                        = [(SOME "f", SOME "g: h")])
      val () = checkBool "a blank continuation line does not end the headers"
                 (true, headersOf "H: v\r\n \r\nI: w" = [("H", "v"), ("I", "w")])
      val () = checkBool "value that starts on the next line"
                 (true, headersOf "H:\r\n v" = hv)

      val () = section "header injection"
      fun invalidType n mt =
        checkBool n (true, (ignore (MediaType.format mt); false)
                           handle MediaType.Invalid _ => true)
      fun invalidBuild n (bd, ps) =
        checkBool n (true, (ignore (Multipart.build { boundary = bd, parts = ps })
                           ; false)
                           handle Multipart.Invalid _ => true)
      val () = invalidType "CRLF in a parameter value"
                 { typ = "text", subtype = "plain"
                 , params = [("charset", "a\r\nX-Evil: 1")] }
      val () = invalidType "parameter name not a token"
                 { typ = "text", subtype = "plain", params = [("a=b;c", "d")] }
      val () = invalidType "type not a token"
                 { typ = "text\r\n", subtype = "plain", params = [] }
      val mixed = { typ = "Text", subtype = "HTML", params = [("Charset", "UTF-8")] }
      val () = checkString "format lowercases names, not values"
                 ("text/html; charset=UTF-8", MediaType.format mixed)
      val () = checkBool "param finds a mixed-case name"
                 (true, MediaType.param mixed "charset" = SOME "UTF-8")
      val () = checkString "tab and non-ASCII values still pass"
                 ("text/plain; a=\"\t\195\169\"",
                  MediaType.format { typ = "text", subtype = "plain"
                                   , params = [("a", "\t\195\169")] })
      val () = invalidBuild "CRLF in a header value"
                 (b, [{ headers = [("A", "v\r\nEvil: 1")], body = "" }])
      val () = invalidBuild "bare LF in a header value"
                 (b, [{ headers = [("A", "v\n w")], body = "" }])
      val () = invalidBuild "CRLF in a header name"
                 (b, [{ headers = [("A\r\nB", "v")], body = "" }])
      val () = invalidBuild "delimiter inside a body"
                 (b, [{ headers = [], body = "x\r\n--b--" }])
      val () = invalidBuild "delimiter at the start of a body"
                 (b, [{ headers = [], body = "--b--" }])
      val () = invalidBuild "empty boundary" ("", [])
      val () = invalidBuild "CRLF in the boundary" ("b\r\nc", [])
      val () = invalidBuild "boundary ending in a space" ("b ", [])
      val () = invalidBuild "boundary of 71" (CharVector.tabulate (71, fn _ => #"b"), [])
      val () = checkString "folded header value still passes"
                 ("--b\r\nA: v;\r\n w\r\n\r\n\r\n--b--\r\n",
                  build [{ headers = [("A", "v;\r\n w")], body = "" }])
      val b70 = CharVector.tabulate (70, fn _ => #"b")
      val () = checkString "boundary of 70"
                 ("--" ^ b70 ^ "--\r\n", Multipart.build { boundary = b70, parts = [] })
    in
      ()
    end
end
