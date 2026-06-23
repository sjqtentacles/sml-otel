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
  in Harness.run () end
end
