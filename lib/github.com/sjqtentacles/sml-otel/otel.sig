(* otel.sig — OpenTelemetry span/trace model. *)

signature OTEL =
sig
  type spanId = string
  type traceId = string

  datatype status = Unset | Ok | Error of string
  datatype kind = Internal | Server | Client | Producer | Consumer

  type attr = string * string
  type event = { name : string, attrs : attr list }

  type span = { traceId : traceId, spanId : spanId, parentSpan : spanId option,
                name : string, kind : kind, startNanos : int, endNanos : int,
                attrs : attr list, events : event list, status : status,
                sampled : bool }
  type context = span option

  datatype node = Node of span * node list

  val newTrace  : string -> span
  val childSpan : context -> string -> span

  val setAttr   : string -> string -> span -> span
  val addEvent  : event -> span -> span
  val setStatus : status -> span -> span
  val setKind   : kind -> span -> span
  val startSpan : int -> span -> span
  val endSpan   : int -> span -> span
  val durationNanos : span -> int

  val inject  : context -> attr list
  val extract : attr list -> context

  val spanForest : span list -> node list
  val spanTree   : span list -> span list   (* retained: returns the root spans *)

  val spanTraceId : span -> traceId
  val spanSpanId  : span -> spanId
  val spanParent  : span -> spanId option

  val toJson      : span -> string
  val spansToJson : span list -> string
end
