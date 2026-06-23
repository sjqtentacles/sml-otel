structure Otel :> OTEL =
struct
  type spanId = string
  type traceId = string
  type span = { traceId : traceId, spanId : spanId, parentSpan : spanId option, name : string }
  type context = span option

  val counter = ref 0
  fun nextId () = (counter := !counter + 1; "id" ^ Int.toString (!counter))

  fun spanTraceId (s : span) =
    let val { traceId = t, spanId = _, parentSpan = _, name = _ } = s in t end
  fun spanSpanId (s : span) =
    let val { traceId = _, spanId = sid, parentSpan = _, name = _ } = s in sid end
  fun spanParent (s : span) =
    let val { traceId = _, spanId = _, parentSpan = p, name = _ } = s in p end

  fun newTrace name = { traceId = nextId (), spanId = nextId (), parentSpan = NONE, name = name }

  fun childSpan (SOME p) name =
    { traceId = spanTraceId p, spanId = nextId (), parentSpan = SOME (spanSpanId p), name = name }
    | childSpan NONE name = newTrace name

  fun inject NONE = []
    | inject (SOME s) = [("traceparent", spanTraceId s ^ "-" ^ spanSpanId s)]

  fun extract [] = NONE
    | extract (("traceparent", v) :: _) =
        let val parts = String.fields (fn c => c = #"-") v
        in case parts of [t,s] => SOME { traceId = t, spanId = s, parentSpan = NONE, name = "" } | _ => NONE end
    | extract (_ :: rest) = extract rest

  fun spanTree spans = List.filter (fn s => spanParent s = NONE) spans
end
