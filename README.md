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

(* Inject trace context into HTTP headers *)
val headers : (string * string) list = Otel.inject ctx
(* [("traceparent", "00-<traceId>-<spanId>-01"), ...] *)

(* Extract from incoming headers *)
val ctx' : Otel.context = Otel.extract headers

(* Reconstruct span hierarchy from a flat list *)
val tree : Otel.span list = Otel.spanTree [root, child]
```

## Types

```sml
type spanId  = string   (* 16-hex-char span identifier *)
type traceId = string   (* 32-hex-char trace identifier *)
type span    = { traceId : traceId, spanId : spanId,
                 parentSpan : spanId option, name : string }
type context = span option
```

## Known limitations

- **In-memory only**: spans are plain records — there is no export to OTLP,
  Jaeger, Zipkin, or any telemetry backend.
- `newTrace` generates span/trace IDs deterministically from an internal counter
  (not cryptographically random); do not use in production distributed systems.
- Baggage and span attributes/events are not modelled.
- W3C `tracestate` header is ignored during `inject`/`extract`.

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
  otel.sml     span creation, inject/extract, spanTree
  otel.mlb
test/
  test.sml     span, propagation, and tree tests
```

## License

MIT. See [LICENSE](LICENSE).
