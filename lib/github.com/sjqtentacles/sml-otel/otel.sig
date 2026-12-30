(* otel.sig — OpenTelemetry span/trace model. *)

signature OTEL =
sig
  type spanId = string
  type traceId = string

  datatype status = Unset | Ok | Error of string
  datatype kind = Internal | Server | Client | Producer | Consumer

  type attr = string * string
  type event = { name : string, attrs : attr list }

  (* `endNanos` is NONE until `endSpan`. Times are IntInf because nanoseconds
     since the Unix epoch do not fit a 32-bit int. *)
  type span = { traceId : traceId, spanId : spanId, parentSpan : spanId option,
                name : string, kind : kind, startNanos : IntInf.int,
                endNanos : IntInf.int option,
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
  val startSpan : IntInf.int -> span -> span
  val endSpan   : IntInf.int -> span -> span

  (* endNanos - startNanos, or NONE for a span that has not been ended. *)
  val durationNanos : span -> IntInf.int option

  val inject  : context -> attr list

  (* Reads the first `traceparent` header (name in any case, value trimmed of
     spaces and tabs). NONE unless the value follows W3C Trace Context: 2-digit
     version other than ff, 32-digit trace id and 16-digit parent id that are
     not all zero, 2-digit flags, all lowercase hex; a version above 00 may
     carry further fields. `sampled` is bit 0 of the flags. The non-standard
     form "traceid-spanid" is still read, when both parts are ASCII letters
     and digits. *)
  val extract : attr list -> context

  (* One tree per root, in input order. A root is a span with no parent, or
     whose parent (same trace, parent's span id) is not in the list. A span
     whose id already occurs above it in its own tree is kept as a leaf. *)
  val spanForest : span list -> node list
  val spanTree   : span list -> span list   (* retained: returns the root spans *)

  val spanTraceId : span -> traceId
  val spanSpanId  : span -> spanId
  val spanParent  : span -> spanId option

  (* `endNanos` is null for a span that has not been ended. *)
  val toJson      : span -> string
  val spansToJson : span list -> string
end
