# sml-otel

[![CI](https://github.com/sjqtentacles/sml-otel/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-otel/actions/workflows/ci.yml)

OpenTelemetry trace and span model for Standard ML. Models W3C
`traceparent`-compatible distributed tracing spans, context propagation
(inject/extract), and span-tree reconstruction.

## API sketch

```sml
(* Start a new root trace *)
val root : Otel.span = Otel.newTrace "http.request"

(* Create a child span *)
val ctx : Otel.context = SOME root
val child : Otel.span = Otel.childSpan ctx "db.query"

(* Enrich a span (immutable updates) *)
val s = Otel.setKind Otel.Client child
val s = Otel.setAttr "db.system" "postgres" s
val s = Otel.addEvent {name = "row.fetched", attrs = [("rows","42")]} s
val s = Otel.setStatus Otel.Ok s
val s = Otel.endSpan 1500 (Otel.startSpan 1000 s)
val d = Otel.durationNanos s                  (* SOME 500; NONE if not ended *)

(* Inject W3C trace context into HTTP headers *)
val headers : (string * string) list = Otel.inject ctx
(* [("traceparent", "00-<32 hex>-<16 hex>-01")] *)

(* Extract from incoming headers: NONE unless the value is a valid W3C
   traceparent (the legacy 2-field form is also read) *)
val ctx' : Otel.context = Otel.extract headers

(* Reconstruct the span hierarchy as a real tree; a span whose parent is not in
   the list (a remote parent) starts its own tree *)
val forest : Otel.node list = Otel.spanForest [root, child]
val roots  : Otel.span list = Otel.spanTree   [root, child]

(* Serialize to JSON (OTLP-ish, deterministic field order) *)
val json : string = Otel.toJson s
val all  : string = Otel.spansToJson [root, child]
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
traces an HTTP request with a nested DB-query span, propagates it through a
W3C `traceparent` header, and renders the span forest and JSON export (output
is byte-identical under MLton and Poly/ML):

```
=== sml-otel demo ===

Span identity:
  trace id      = 00000000000000000000000000000001
  root span id  = 0000000000000002
  child span id = 0000000000000003
  child parent  = 0000000000000002

Durations:
  root  = 2000000ns
  child = 300000ns

W3C traceparent propagation:
  traceparent: 00-00000000000000000000000000000001-0000000000000003-01
  round-trips spanId = true

Span forest:
  - http.request (0000000000000002)
    - db.query (0000000000000003)

JSON export (all spans):
  [{"traceId":"00000000000000000000000000000001","spanId":"0000000000000002","parentSpanId":null,"name":"http.request","kind":"SERVER","startNanos":1000000000,"endNanos":1002000000,"attributes":[{"key":"http.method","value":"GET"},{"key":"http.route","value":"/users/:id"}],"events":[],"status":{"code":"ERROR","message":"downstream timeout"},"sampled":true},{"traceId":"00000000000000000000000000000001","spanId":"0000000000000003","parentSpanId":"0000000000000002","name":"db.query","kind":"CLIENT","startNanos":1000500000,"endNanos":1000800000,"attributes":[{"key":"db.statement","value":"SELECT * FROM users WHERE id = ?"}],"events":[{"name":"retry","attributes":[{"key":"attempt","value":"1"}]}],"status":{"code":"OK"},"sampled":true}]
```

## Types

```sml
type spanId  = string   (* 16-hex-char span identifier *)
type traceId = string   (* 32-hex-char trace identifier *)
datatype status = Unset | Ok | Error of string
datatype kind   = Internal | Server | Client | Producer | Consumer
type attr  = string * string
type event = { name : string, attrs : attr list }
type span  = { traceId : traceId, spanId : spanId, parentSpan : spanId option,
               name : string, kind : kind, startNanos : IntInf.int,
               endNanos : IntInf.int option,   (* NONE until endSpan *)
               attrs : attr list, events : event list, status : status,
               sampled : bool }
type context = span option
datatype node = Node of span * node list
```

## Known limitations

- **In-memory only**: spans are plain records; `toJson`/`spansToJson` produce a
  deterministic, OTLP-like JSON string but there is no network exporter.
- `newTrace`/`childSpan` generate span/trace IDs deterministically from an
  internal counter (not cryptographically random); do not use as-is for
  production distributed systems.
- Timestamps are caller-supplied `IntInf.int` nanoseconds (`startSpan`/`endSpan`);
  the library does not read a clock.
- W3C `tracestate` and baggage headers are not modelled (only `traceparent`).

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-otel
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-otel/otel.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-otel/
  otel.sig     OTEL signature
  otel.sml     span creation/enrichment, W3C inject/extract, forest, JSON export
  otel.mlb
test/
  test.sml     span, propagation, and tree tests
```

## License

MIT. See [LICENSE](LICENSE).
