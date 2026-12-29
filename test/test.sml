structure Tests =
struct
  open Harness
  structure O = Otel
  fun run () =
  let
    val root = O.newTrace "root"
    val child = O.childSpan (SOME root) "child"
    val () = section "parent/child span tree"
    val () = check "child shares trace" (O.spanTraceId root = O.spanTraceId child)
    val () = check "child has parent" (O.spanParent child = SOME (O.spanSpanId root))
    val () = checkInt "tree one root" (1, List.length (O.spanTree [root, child]))
    val ctx = O.extract (O.inject (SOME child))
    val () = check "context propagation" (case ctx of SOME s => O.spanSpanId s = O.spanSpanId child | NONE => false)

    val () = section "timing"
    val s1 = O.endSpan 500 (O.startSpan 100 root)
    val () = check "duration" (O.durationNanos s1 = SOME 400)
    val () = check "duration of a span not ended"
      (O.durationNanos (O.startSpan 1000 root) = NONE)
    val () = check "an end time of 0 is a time"
      (O.durationNanos (O.endSpan 0 (O.startSpan ~7 root)) = SOME 7)
    val () = check "new spans are not ended"
      (List.all (fn SOME (s : O.span) => #endNanos s = NONE | NONE => false)
         [SOME root, SOME child, O.extract (O.inject (SOME root))])
    val () = check "duration above 2^31"
      (O.durationNanos (O.endSpan 2000000000 (O.startSpan ~2000000000 root)) = SOME 4000000000)
    val epoch = O.endSpan 1700000003000000001 (O.startSpan 1700000000000000000 root)
    val () = check "epoch nanoseconds" (O.durationNanos epoch = SOME 3000000001)

    val () = section "attributes / events / status / kind"
    val s2 = O.setAttr "http.method" "GET" root
    val s3 = O.setStatus (O.Error "boom") (O.setKind O.Server s2)
    val s4 = O.addEvent { name = "retry", attrs = [("n","1")] } s3
    val () = check "attr stored" (#attrs s2 = [("http.method","GET")])
    val () = check "status stored" (case #status s3 of O.Error m => m = "boom" | _ => false)
    val () = check "kind stored" (#kind s3 = O.Server)
    val () = checkInt "one event" (1, List.length (#events s4))

    val () = section "W3C traceparent"
    val headers = O.inject (SOME child)
    val tp = case headers of (("traceparent", v) :: _) => v | _ => ""
    val parts = String.fields (fn c => c = #"-") tp
    val () = checkInt "four parts" (4, List.length parts)
    val () = check "version 00" (case parts of (v :: _) => v = "00" | _ => false)
    val () = check "traceid 32 hex" (case parts of (_ :: t :: _) => size t = 32 | _ => false)
    val () = check "spanid 16 hex" (case parts of (_ :: _ :: sp :: _) => size sp = 16 | _ => false)
    val () = check "flag 01 sampled" (case parts of [_,_,_,f] => f = "01" | _ => false)
    val () = check "extract round-trips spanId"
      (case O.extract headers of SOME s => O.spanSpanId s = O.spanSpanId child | NONE => false)
    val () = check "legacy 2-field extract"
      (case O.extract [("traceparent", "tid-sid")] of SOME s => O.spanSpanId s = "sid" | NONE => false)

    val () = section "traceparent validation"
    val tid = "0af7651916cd43dd8448eb211c80319c"
    val sid = "b7ad6b7169203331"
    fun ext v = O.extract [("traceparent", v)]
    fun rejects name v = check name (not (Option.isSome (ext v)))
    fun sampledIs name (b, flags) =
      check name (case ext ("00-" ^ tid ^ "-" ^ sid ^ "-" ^ flags) of
                      SOME s => O.spanTraceId s = tid andalso O.spanSpanId s = sid
                                andalso #sampled s = b
                    | NONE => false)
    val () = sampledIs "flags 00 not sampled" (false, "00")
    val () = sampledIs "flags 01 sampled" (true, "01")
    val () = sampledIs "flags 02 not sampled" (false, "02")
    val () = sampledIs "flags 03 sampled" (true, "03")
    val () = sampledIs "flags fe not sampled" (false, "fe")
    val () = sampledIs "flags ff sampled" (true, "ff")
    val () = rejects "short ids" "00-zz-yy-01"
    val () = rejects "line break in id" "00-abc\r\nEvil: 1-sid-01"
    val () = rejects "line break in 2-field form" "abc\r\nEvil: 1-sid"
    val () = rejects "empty 2-field form" "-"
    val () = rejects "non-hex trace id" ("00-" ^ "g" ^ String.extract (tid, 1, NONE) ^ "-" ^ sid ^ "-01")
    val () = rejects "uppercase trace id" ("00-" ^ String.map Char.toUpper tid ^ "-" ^ sid ^ "-01")
    val () = rejects "zero trace id" ("00-00000000000000000000000000000000-" ^ sid ^ "-01")
    val () = rejects "zero parent id" ("00-" ^ tid ^ "-0000000000000000-01")
    val () = rejects "one-digit flags" ("00-" ^ tid ^ "-" ^ sid ^ "-1")
    val () = rejects "version ff" ("ff-" ^ tid ^ "-" ^ sid ^ "-01")
    val () = rejects "version 00 with extra field" ("00-" ^ tid ^ "-" ^ sid ^ "-01-x")
    val () = check "higher version with extra field"
      (case ext ("cc-" ^ tid ^ "-" ^ sid ^ "-01-what") of
           SOME s => O.spanSpanId s = sid andalso #sampled s | NONE => false)
    val good = "00-" ^ tid ^ "-" ^ sid ^ "-01"
    fun reads name h = check name
      (case O.extract h of SOME s => O.spanSpanId s = sid | NONE => false)
    val () = reads "header name Traceparent" [("Traceparent", good)]
    val () = reads "header name TRACEPARENT after others" [("Host", "h"), ("TRACEPARENT", good)]
    val () = reads "optional whitespace around value" [("traceparent", " \t" ^ good ^ "\t ")]

    val () = section "span forest"
    val forest = O.spanForest [root, child]
    val () = checkInt "one root node" (1, List.length forest)
    val () = check "root has one child"
      (case forest of [O.Node (_, kids)] => List.length kids = 1 | _ => false)

    fun mk (t, i, p) : O.span =
      { traceId = t, spanId = i, parentSpan = p, name = "", kind = O.Internal,
        startNanos = 0, endNanos = NONE, attrs = [], events = [], status = O.Unset,
        sampled = true }
    fun showNode (O.Node (s, kids)) = O.spanSpanId s ^ "(" ^ String.concat (List.map showNode kids) ^ ")"
    fun forestOf spans = String.concat (List.map showNode (O.spanForest spans))
    val () = checkString "span with remote parent is a root"
      ("3(4())", forestOf [mk ("t", "3", SOME "2"), mk ("t", "4", SOME "3")])
    val () = checkString "local and remote roots in input order"
      ("3()1(2())", forestOf [mk ("t", "3", SOME "9"), mk ("t", "1", NONE), mk ("t", "2", SOME "1")])
    val () = checkString "parent id in another trace does not match"
      ("1()2()", forestOf [mk ("t", "1", NONE), mk ("u", "2", SOME "1")])
    val () = checkString "same ids in two traces stay apart"
      ("1(2())1(2())", forestOf [mk ("t", "1", NONE), mk ("t", "2", SOME "1"),
                                 mk ("u", "1", NONE), mk ("u", "2", SOME "1")])
    val () = checkString "repeated id under itself terminates"
      ("2(2())", forestOf [mk ("t", "2", NONE), mk ("t", "2", SOME "2")])
    val () = checkString "repeated ids along a path terminate"
      ("2(3(1(2()))3(1(2())))",
       forestOf [mk ("t", "2", NONE), mk ("t", "3", SOME "2"), mk ("t", "1", SOME "3"),
                 mk ("t", "2", SOME "1"), mk ("t", "3", SOME "2")])

    val () = section "JSON export"
    val js = O.toJson s4
    val () = check "json has name" (String.isSubstring "\"name\":\"root\"" js)
    val () = check "json has traceId" (String.isSubstring "\"traceId\"" js)
    val () = check "json has kind SERVER" (String.isSubstring "SERVER" js)
    val () = check "json escapes attr" (String.isSubstring "http.method" js)
    fun hasJson name (part, s) = check name (String.isSubstring part (O.toJson s))
    val () = hasJson "control characters escaped"
      ("\"value\":\"\\u0000\\u0001\\b\\t\\n\\u000b\\f\\r\\u001f \"",
       O.setAttr "k" "\000\001\b\t\n\v\f\r\031 " root)
    val () = hasJson "negative timestamps use a minus sign"
      ("\"startNanos\":-5,\"endNanos\":-1,", O.endSpan ~1 (O.startSpan ~5 root))
    val () = hasJson "epoch timestamps"
      ("\"startNanos\":1700000000000000000,\"endNanos\":1700000003000000001,", epoch)
    val () = hasJson "null end time for a span not ended"
      ("\"startNanos\":5,\"endNanos\":null,", O.startSpan 5 root)
    val () = check "spansToJson is array" (String.isPrefix "[" (O.spansToJson [root, child]))
  in Harness.run () end
end
