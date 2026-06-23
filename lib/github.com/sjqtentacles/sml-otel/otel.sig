(* otel.sig — OpenTelemetry span/trace model. *)

signature OTEL =
sig
  type spanId = string
  type traceId = string
  type span = { traceId : traceId, spanId : spanId, parentSpan : spanId option, name : string }
  type context = span option

  val newTrace : string -> span
  val childSpan : context -> string -> span
  val inject : context -> (string * string) list
  val extract : (string * string) list -> context
  val spanTree : span list -> span list
  val spanTraceId : span -> traceId
  val spanSpanId : span -> spanId
  val spanParent : span -> spanId option
end
