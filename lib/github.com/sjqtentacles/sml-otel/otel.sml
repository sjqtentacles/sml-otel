(* otel.sml — OpenTelemetry span/trace model. *)

structure Otel :> OTEL =
struct
  type spanId = string
  type traceId = string

  datatype status = Unset | Ok | Error of string
  datatype kind = Internal | Server | Client | Producer | Consumer

  type attr = string * string
  type event = { name : string, attrs : attr list }

  type span = { traceId : traceId, spanId : spanId, parentSpan : spanId option,
                name : string, kind : kind, startNanos : IntInf.int,
                endNanos : IntInf.int option,
                attrs : attr list, events : event list, status : status,
                sampled : bool }
  type context = span option

  datatype node = Node of span * node list

  val counter = ref 0
  fun nextNum () = (counter := !counter + 1; !counter)

  (* lowercase hex of an int, left-padded with zeros to `width` chars *)
  fun hex width n =
    let
      val s = if n = 0 then "0"
              else
                let
                  fun digit d = String.sub ("0123456789abcdef", d)
                  fun go (x, acc) =
                    if x = 0 then acc else go (x div 16, String.str (digit (x mod 16)) ^ acc)
                in go (n, "") end
    in StringCvt.padLeft #"0" width s end

  fun newTraceId () = hex 32 (nextNum ())
  fun newSpanId () = hex 16 (nextNum ())

  fun spanTraceId (s : span) = #traceId s
  fun spanSpanId (s : span) = #spanId s
  fun spanParent (s : span) = #parentSpan s

  fun newTrace name =
    { traceId = newTraceId (), spanId = newSpanId (), parentSpan = NONE,
      name = name, kind = Internal, startNanos = 0 : IntInf.int, endNanos = NONE,
      attrs = [], events = [], status = Unset, sampled = true }

  fun childSpan (SOME (p : span)) name =
        { traceId = #traceId p, spanId = newSpanId (), parentSpan = SOME (#spanId p),
          name = name, kind = Internal, startNanos = 0 : IntInf.int, endNanos = NONE,
          attrs = [], events = [], status = Unset, sampled = #sampled p }
    | childSpan NONE name = newTrace name

  fun withSpan (s : span)
        { kind, startNanos, endNanos, attrs, events, status } =
    { traceId = #traceId s, spanId = #spanId s, parentSpan = #parentSpan s,
      name = #name s, kind = kind, startNanos = startNanos, endNanos = endNanos,
      attrs = attrs, events = events, status = status, sampled = #sampled s }

  fun setAttr k v (s : span) =
    withSpan s { kind = #kind s, startNanos = #startNanos s, endNanos = #endNanos s,
                 attrs = #attrs s @ [(k, v)], events = #events s, status = #status s }

  fun addEvent e (s : span) =
    withSpan s { kind = #kind s, startNanos = #startNanos s, endNanos = #endNanos s,
                 attrs = #attrs s, events = #events s @ [e], status = #status s }

  fun setStatus st (s : span) =
    withSpan s { kind = #kind s, startNanos = #startNanos s, endNanos = #endNanos s,
                 attrs = #attrs s, events = #events s, status = st }

  fun setKind k (s : span) =
    withSpan s { kind = k, startNanos = #startNanos s, endNanos = #endNanos s,
                 attrs = #attrs s, events = #events s, status = #status s }

  fun startSpan t (s : span) =
    withSpan s { kind = #kind s, startNanos = t, endNanos = #endNanos s,
                 attrs = #attrs s, events = #events s, status = #status s }

  fun endSpan t (s : span) =
    withSpan s { kind = #kind s, startNanos = #startNanos s, endNanos = SOME t,
                 attrs = #attrs s, events = #events s, status = #status s }

  fun durationNanos (s : span) =
    Option.map (fn t => t - #startNanos s) (#endNanos s)

  (* ---- W3C traceparent propagation ---- *)
  fun traceparentValue (s : span) =
    "00-" ^ #traceId s ^ "-" ^ #spanId s ^ "-" ^ (if #sampled s then "01" else "00")

  fun inject NONE = []
    | inject (SOME s) = [("traceparent", traceparentValue s)]

  (* span reconstructed from propagation; non-id fields defaulted *)
  fun spanFromIds (t, sid, sampled) =
    { traceId = t, spanId = sid, parentSpan = NONE, name = "",
      kind = Internal, startNanos = 0 : IntInf.int, endNanos = NONE, attrs = [], events = [],
      status = Unset, sampled = sampled }

  (* exactly n lowercase hex digits *)
  fun isHex n s =
    String.size s = n andalso
    CharVector.all (fn c => Char.isDigit c orelse (c >= #"a" andalso c <= #"f")) s

  fun isId n s = isHex n s andalso CharVector.exists (fn c => c <> #"0") s

  (* bit 0 of the flags byte: the low bit of its last hex digit *)
  fun sampledFlag flags =
    CharVector.exists (fn c => c = String.sub (flags, 1)) "13579bdf"

  fun isAlnum s = s <> "" andalso
    CharVector.all (fn c => Char.isAscii c andalso Char.isAlphaNum c) s

  fun parseTraceparent v =
    case String.fields (fn c => c = #"-") v of
        ver :: t :: s :: flags :: more =>
          if isHex 2 ver andalso ver <> "ff"
             andalso (ver <> "00" orelse List.null more)
             andalso isId 32 t andalso isId 16 s andalso isHex 2 flags
          then SOME (spanFromIds (t, s, sampledFlag flags))
          else NONE
      | [t, s] =>  (* legacy 2-field form *)
          if isAlnum t andalso isAlnum s then SOME (spanFromIds (t, s, true)) else NONE
      | _ => NONE

  fun trimOws s =
    let fun ows c = c = #" " orelse c = #"\t"
    in Substring.string (Substring.dropr ows (Substring.dropl ows (Substring.full s))) end

  fun extract [] = NONE
    | extract ((k, v) :: rest) =
        if String.map Char.toLower k = "traceparent"
        then parseTraceparent (trimOws v)
        else extract rest

  (* ---- tree / forest ---- *)
  fun spanForest spans =
    let
      fun childrenOf (p : span) =
        List.filter (fn (s : span) => #parentSpan s = SOME (#spanId p)
                                      andalso #traceId s = #traceId p) spans
      (* path: ids above s. Children share its trace, so span ids suffice. *)
      fun build path (s : span) =
        if List.exists (fn i => i = #spanId s) path then Node (s, [])
        else Node (s, List.map (build (#spanId s :: path)) (childrenOf s))
      fun isRoot (s : span) =
        case #parentSpan s of
            NONE => true
          | SOME pid => not (List.exists (fn (p : span) =>
              #spanId p = pid andalso #traceId p = #traceId s) spans)
    in List.map (build []) (List.filter isRoot spans) end

  fun spanTree spans = List.filter (fn (s : span) => #parentSpan s = NONE) spans

  (* ---- JSON ---- *)
  fun jsonEscape s =
    let
      fun esc c =
        case c of
            #"\"" => "\\\""
          | #"\\" => "\\\\"
          | #"\n" => "\\n"
          | #"\t" => "\\t"
          | #"\r" => "\\r"
          | #"\b" => "\\b"
          | #"\f" => "\\f"
          | _ => if c < #" " then "\\u" ^ hex 4 (Char.ord c) else String.str c
    in String.concat (List.map esc (String.explode s)) end

  fun jstr s = "\"" ^ jsonEscape s ^ "\""
  fun jint n = String.map (fn #"~" => #"-" | c => c) (IntInf.toString n)
  fun jfield (k, v) = jstr k ^ ":" ^ v

  fun kindStr Internal = "INTERNAL"
    | kindStr Server = "SERVER"
    | kindStr Client = "CLIENT"
    | kindStr Producer = "PRODUCER"
    | kindStr Consumer = "CONSUMER"

  fun statusJson Unset = "{" ^ jfield ("code", jstr "UNSET") ^ "}"
    | statusJson Ok = "{" ^ jfield ("code", jstr "OK") ^ "}"
    | statusJson (Error msg) =
        "{" ^ jfield ("code", jstr "ERROR") ^ "," ^ jfield ("message", jstr msg) ^ "}"

  fun attrsJson attrs =
    "[" ^ String.concatWith ","
      (List.map (fn (k, v) => "{" ^ jfield ("key", jstr k) ^ "," ^ jfield ("value", jstr v) ^ "}") attrs)
    ^ "]"

  fun eventJson (e : event) =
    "{" ^ jfield ("name", jstr (#name e)) ^ "," ^ jfield ("attributes", attrsJson (#attrs e)) ^ "}"

  fun eventsJson evs =
    "[" ^ String.concatWith "," (List.map eventJson evs) ^ "]"

  fun parentJson NONE = "null"
    | parentJson (SOME p) = jstr p

  fun toJson (s : span) =
    "{" ^ String.concatWith ","
      [ jfield ("traceId", jstr (#traceId s)),
        jfield ("spanId", jstr (#spanId s)),
        jfield ("parentSpanId", parentJson (#parentSpan s)),
        jfield ("name", jstr (#name s)),
        jfield ("kind", jstr (kindStr (#kind s))),
        jfield ("startNanos", jint (#startNanos s)),
        jfield ("endNanos", case #endNanos s of SOME t => jint t | NONE => "null"),
        jfield ("attributes", attrsJson (#attrs s)),
        jfield ("events", eventsJson (#events s)),
        jfield ("status", statusJson (#status s)),
        jfield ("sampled", if #sampled s then "true" else "false") ]
    ^ "}"

  fun spansToJson spans =
    "[" ^ String.concatWith "," (List.map toJson spans) ^ "]"
end
