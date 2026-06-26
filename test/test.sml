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
    val () = checkInt "duration" (400, O.durationNanos s1)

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

    val () = section "span forest"
    val forest = O.spanForest [root, child]
    val () = checkInt "one root node" (1, List.length forest)
    val () = check "root has one child"
      (case forest of [O.Node (_, kids)] => List.length kids = 1 | _ => false)

    val () = section "JSON export"
    val js = O.toJson s4
    val () = check "json has name" (String.isSubstring "\"name\":\"root\"" js)
    val () = check "json has traceId" (String.isSubstring "\"traceId\"" js)
    val () = check "json has kind SERVER" (String.isSubstring "SERVER" js)
    val () = check "json escapes attr" (String.isSubstring "http.method" js)
    val () = check "spansToJson is array" (String.isPrefix "[" (O.spansToJson [root, child]))
  in Harness.run () end
end
