(* demo.sml - a small HTTP-request trace: a server span with a nested
   client span, W3C traceparent propagation, a span forest, and JSON
   export. Deterministic: fixed literal timestamps only, no wall clock. *)

structure O = Otel

val () = print "=== sml-otel demo ===\n\n"

val root = O.newTrace "http.request"
val root = O.setKind O.Server root
val root = O.setAttr "http.method" "GET" root
val root = O.setAttr "http.route" "/users/:id" root
val root = O.startSpan 1000000000 root

val child = O.childSpan (SOME root) "db.query"
val child = O.setKind O.Client child
val child = O.setAttr "db.statement" "SELECT * FROM users WHERE id = ?" child
val child = O.startSpan 1000500000 child
val child = O.addEvent { name = "retry", attrs = [("attempt", "1")] } child
val child = O.endSpan 1000800000 child
val child = O.setStatus O.Ok child

val root = O.endSpan 1002000000 root
val root = O.setStatus (O.Error "downstream timeout") root

val () = print "Span identity:\n"
val () = print ("  trace id      = " ^ O.spanTraceId root ^ "\n")
val () = print ("  root span id  = " ^ O.spanSpanId root ^ "\n")
val () = print ("  child span id = " ^ O.spanSpanId child ^ "\n")
val () = print ("  child parent  = " ^ (case O.spanParent child of SOME p => p | NONE => "(none)") ^ "\n")

val () = print "\nDurations:\n"
fun showDuration s =
  case O.durationNanos s of
      SOME d => IntInf.toString d ^ "ns"
    | NONE => "(not ended)"
val () = print ("  root  = " ^ showDuration root ^ "\n")
val () = print ("  child = " ^ showDuration child ^ "\n")

val () = print "\nW3C traceparent propagation:\n"
val headers = O.inject (SOME child)
val () = List.app (fn (k, v) => print ("  " ^ k ^ ": " ^ v ^ "\n")) headers
val roundTrip = case O.extract headers of
                    SOME s => O.spanSpanId s = O.spanSpanId child
                  | NONE => false
val () = print ("  round-trips spanId = " ^ Bool.toString roundTrip ^ "\n")

val () = print "\nSpan forest:\n"
fun printNode indent (O.Node (s, kids)) =
  ( print (indent ^ "- " ^ (#name s) ^ " (" ^ O.spanSpanId s ^ ")\n")
  ; List.app (printNode (indent ^ "  ")) kids )
val () = List.app (printNode "  ") (O.spanForest [root, child])

val () = print "\nJSON export (all spans):\n"
val () = print ("  " ^ O.spansToJson [root, child] ^ "\n")
