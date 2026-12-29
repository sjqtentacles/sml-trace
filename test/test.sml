(* Tests for sml-trace.

   All identifier sequences are deterministic given a fixed seed, so the
   suite is byte-identical on MLton and Poly/ML. *)

structure TraceTests =
struct
  open Harness

  (* Structural JSON equality (from sml-json's own test suite). *)
  open Json
  fun jsonEq (a, b) =
      case (a, b) of
          (JNull, JNull) => true
        | (JBool x, JBool y) => x = y
        | (JInt x, JInt y) => x = y
        | (JReal x, JReal y) => Real.abs (x - y) < 1E~9
        | (JStr x, JStr y) => x = y
        | (JArr xs, JArr ys) => listEq (xs, ys)
        | (JObj xs, JObj ys) => memEq (xs, ys)
        | _ => false
  and listEq (xs, ys) =
      length xs = length ys andalso ListPair.all jsonEq (xs, ys)
  and memEq (xs, ys) =
      length xs = length ys andalso
      ListPair.all (fn ((k1, v1), (k2, v2)) => k1 = k2 andalso jsonEq (v1, v2))
                   (xs, ys)

  fun checkJson name (expected, actual) =
    checkBool name (true, jsonEq (expected, actual))

  (* Look up a key in a JObj; returns NONE if the json isn't an object. *)
  fun lookup k (JObj obj) =
    (case List.find (fn (k', _) => k' = k) obj of
         SOME (_, v) => SOME v
       | NONE => NONE)
    | lookup _ _ = NONE

  fun run () =
    let
      val () = section "TraceId hex round-trip"

      val tid = (#1 (Trace.TraceId.generate 0w42))
      val tidHex = Trace.TraceId.toHex tid
      val () = checkInt "TraceId hex length = 32" (32, String.size tidHex)
      val () = checkBool "TraceId hex is lowercase hex" (true,
        CharVector.all (fn c => Char.isHexDigit c andalso
                                 (not (Char.isAlpha c) orelse Char.isLower c))
                        tidHex)
      val tidRound = Trace.TraceId.fromHex tidHex
      val () = checkBool "TraceId round-trip" (true,
        case tidRound of SOME t => Trace.TraceId.eq (t, tid) | NONE => false)

      (* Known fixed vector: fromHex of a literal round-trips to same string. *)
      val known = "0123456789abcdef0123456789abcdef"
      val () = checkBool "TraceId known vector round-trip" (true,
        case Trace.TraceId.fromHex known of
            SOME t => Trace.TraceId.toHex t = known
          | NONE => false)
      (* Bad inputs: NONE. *)
      val () = checkBool "TraceId fromHex bad length = NONE" (true,
        not (Option.isSome (Trace.TraceId.fromHex "abc")))
      val () = checkBool "TraceId fromHex bad chars = NONE" (true,
        not (Option.isSome (Trace.TraceId.fromHex "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz")))

      val () = section "SpanId hex round-trip"

      val sid = #1 (Trace.SpanId.generate 0w42)
      val sidHex = Trace.SpanId.toHex sid
      val () = checkInt "SpanId hex length = 16" (16, String.size sidHex)
      val () = checkBool "SpanId round-trip" (true,
        case Trace.SpanId.fromHex sidHex of
            SOME s => Trace.SpanId.eq (s, sid) | NONE => false)
      val known2 = "0123456789abcdef"
      val () = checkBool "SpanId known vector round-trip" (true,
        case Trace.SpanId.fromHex known2 of
            SOME s => Trace.SpanId.toHex s = known2
          | NONE => false)

      val () = section "TraceContext encode/decode (W3C traceparent)"

      (* W3C example: version 00, 32-hex traceId, 16-hex spanId, 2-hex flags. *)
      val tid2 = valOf (Trace.TraceId.fromHex
                          "4bf92f3577b34da6a3ce929d0e0e4736")
      val sid2 = valOf (Trace.SpanId.fromHex "00f067aa0ba902b7")
      val tp = Trace.TraceContext.encode (tid2, sid2, 0w1)
      val () = checkString "encode matches W3C example"
        ("00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01", tp)

      val dec = Trace.TraceContext.decode tp
      val () = checkBool "decode W3C example succeeds" (true,
        Option.isSome dec)
      val {traceId = dtid, spanId = dsid, flags = dflags} = valOf dec
      val () = checkBool "decode traceId matches" (true,
        Trace.TraceId.eq (dtid, tid2))
      val () = checkBool "decode spanId matches" (true,
        Trace.SpanId.eq (dsid, sid2))
      val () = checkBool "decode flags = 1" (true, dflags = 0w1)

      (* Round-trip: encode then decode preserves fields. *)
      val tp2 = Trace.TraceContext.encode (tid2, sid2, 0w0)
      val dec2 = Trace.TraceContext.decode tp2
      val () = checkBool "round-trip flags=0" (true,
        case dec2 of
            SOME {flags, ...} => flags = 0w0
          | NONE => false)

      (* Invalid: all-zero traceId is rejected by decode. *)
      val badTp = "00-00000000000000000000000000000000-00f067aa0ba902b7-01"
      val () = checkBool "decode rejects all-zero traceId" (true,
        not (Option.isSome (Trace.TraceContext.decode badTp)))
      (* Invalid: all-zero spanId is rejected. *)
      val badTp2 = "00-4bf92f3577b34da6a3ce929d0e0e4736-0000000000000000-01"
      val () = checkBool "decode rejects all-zero spanId" (true,
        not (Option.isSome (Trace.TraceContext.decode badTp2)))
      (* Invalid: bad length. *)
      val () = checkBool "decode rejects bad length" (true,
        not (Option.isSome (Trace.TraceContext.decode "garbage")))

      val () = section "Span lifecycle"

      val s0 = Trace.start
        { traceId = tid2, spanId = sid2, parentSpanId = NONE,
          name = "root", kind = Trace.Server, startTime = 10 }
      val () = checkBool "start: endTime = NONE" (true, #endTime s0 = NONE)
      val () = checkString "start: name" ("root", #name s0)
      val () = checkBool "start: status = Unset" (true, #status s0 = Trace.Unset)
      val () = checkInt "start: no attrs" (0, List.length (#attributes s0))

      val s1 = Trace.addAttr (s0, "http.method", Trace.AStr "GET")
      val s1 = Trace.addAttr (s1, "http.status", Trace.AInt 200)
      val () = checkInt "after addAttr: 2 attrs" (2, List.length (#attributes s1))

      val s2 = Trace.addEvent (s1, { name = "dispatch", time = 12,
                                      attributes = [] })
      val () = checkInt "after addEvent: 1 event" (1, List.length (#events s2))

      val s3 = Trace.finish (s2, 15)
      val () = checkBool "finish: endTime = SOME 15" (true, #endTime s3 = SOME 15)
      val () = checkBool "finish: Unset -> Ok" (true, #status s3 = Trace.Ok)

      val () = section "parent-child nesting"

      val tr0 = Trace.init 0w123
      val (tr1, _) = Trace.startSpan (tr0,
        { name = "root", kind = Trace.Server, parent = NONE })
      val rootSpan = valOf (Trace.currentSpan tr1)
      val rootTid = #traceId rootSpan
      val rootSid = #spanId rootSpan
      val () = checkBool "root has no parent" (true,
        not (Option.isSome (#parentSpanId rootSpan)))

      val (tr2, childSid) = Trace.startSpan (tr1,
        { name = "child", kind = Trace.Client, parent = NONE })
      val childSpan = valOf (Trace.currentSpan tr2)
      val () = checkBool "child parentSpanId = root spanId" (true,
        case #parentSpanId childSpan of
            SOME s => Trace.SpanId.eq (s, rootSid)
          | NONE => false)
      val () = checkBool "child inherits root traceId" (true,
        Trace.TraceId.eq (#traceId childSpan, rootTid))
      val () = checkBool "child spanId != root spanId" (true,
        not (Trace.SpanId.eq (childSid, rootSid)))

      val (tr3, _) = Trace.endSpan (tr2, Trace.Ok)
      val () = checkBool "after endSpan: stack back to root" (true,
        case Trace.currentSpan tr3 of
            SOME s => Trace.SpanId.eq (#spanId s, rootSid)
          | NONE => false)
      val (tr4, _) = Trace.endSpan (tr3, Trace.Ok)
      val () = checkBool "after endSpan: stack empty" (true,
        not (Option.isSome (Trace.currentSpan tr4)))
      val () = checkInt "finishedSpans count = 2" (2,
        List.length (Trace.finishedSpans tr4))
      (* finishedSpans is oldest-first, so root is first. *)
      val finished = Trace.finishedSpans tr4
      val () = checkBool "first finished is root" (true,
        #name (List.hd finished) = "root")
      val () = checkBool "second finished is child" (true,
        #name (List.nth (finished, 1)) = "child")

      val () = section "OTLP JSON structure"

      val otlp = Trace.OtlpExport.toJson finished
      (* Top-level shape: { resourceSpans: [ { resource, scopeSpans } ] }. *)
      val rsArr : Json.json list =
        case otlp of
            JObj [("resourceSpans", JArr rs)] => rs
          | _ => []
      val () = checkInt "one resourceSpans entry" (1, List.length rsArr)
      val rsObj : Json.json =
        case rsArr of
            [o'] => o'
          | _ => JNull
      val hasResource = Option.isSome (lookup "resource" rsObj)
      val () = checkBool "resourceSpans has resource" (true, hasResource)
      val scopeSpans =
        case lookup "scopeSpans" rsObj of
            SOME (JArr ss) => ss
          | _ => []
      val () = checkInt "one scopeSpans entry" (1, List.length scopeSpans)
      val spans =
        (case scopeSpans of
             [jobj] =>
               (case lookup "spans" jobj of
                    SOME (JArr s) => s | _ => [])
           | _ => [])
      val () = checkInt "two spans in OTLP" (2, List.length spans)
      (* Each span has traceId, spanId, name, kind, startTimeUnixNano, ... *)
      val firstSpan =
        case spans of
            (JObj _) :: _ => SOME (List.hd spans)
          | _ => NONE
      val () = checkBool "first span has traceId" (true,
        case firstSpan of
            SOME jobj => Option.isSome (lookup "traceId" jobj)
          | NONE => false)
      val () = checkBool "first span has name = root" (true,
        case firstSpan of
            SOME jobj =>
              (case lookup "name" jobj of SOME (JStr n) => n = "root" | _ => false)
          | NONE => false)

      (* Explicit shape check: the second span has parentSpanId = root's. *)
      val secondSpan =
        case spans of
            [_, s2'] => SOME s2'
          | _ => NONE
      val () = checkBool "second span has parentSpanId" (true,
        case secondSpan of
            SOME jobj =>
              (case lookup "parentSpanId" jobj of
                   SOME (JStr _) => true | _ => false)
          | NONE => false)

      val () = section "large integers serialize losslessly (no overflow)"

      (* A realistic Unix *nanosecond* timestamp (~1.72e18). It exceeds 2^31
         (MLton's default fixed-width `int` max, ~2.1e9) AND is representable
         only because timestamps are carried as arbitrary-precision `IntInf`;
         a fixed-width `int` would overflow under MLton before we ever reach
         JSON. We build a span with this start/end time, export to OTLP/JSON,
         serialize, and assert the exact decimal digits survive round-unmodified. *)
      val nanoStart : IntInf.int = 1719878400123456789
      val nanoEnd   : IntInf.int = 1719878400987654321
      val bigSpan =
        Trace.finish
          (Trace.addAttr
             (Trace.start
                { traceId = tid2, spanId = sid2, parentSpanId = NONE,
                  name = "nano", kind = Trace.Server, startTime = nanoStart },
              (* An integer attribute at MLton's 32-bit int ceiling (2^31-1):
                 the largest value a machine `int` can hold on both compilers,
                 so it converts to IntInf and prints without truncation. *)
              "http.request_size", Trace.AInt 2147483647),
           nanoEnd)
      val bigJson = Trace.OtlpExport.toJson [bigSpan]
      (* Serialize with the vendored minifier and look for the exact digits. *)
      val bigStr = JsonPretty.toString bigJson
      fun contains (hay, needle) =
        let val n = String.size needle and h = String.size hay
            fun at i = i + n <= h andalso String.substring (hay, i, n) = needle
            fun go i = i + n <= h andalso (at i orelse go (i + 1))
        in go 0 end
      val () = checkBool "nanosecond startTime serializes to exact digits" (true,
        contains (bigStr, "1719878400123456789"))
      val () = checkBool "nanosecond endTime serializes to exact digits" (true,
        contains (bigStr, "1719878400987654321"))
      val () = checkBool "large int attribute serializes to exact digits" (true,
        contains (bigStr, "2147483647"))
      (* The exported startTimeUnixNano JInt carries the exact IntInf value. *)
      val () = checkBool "startTimeUnixNano JInt is exact" (true,
        case lookup "startTimeUnixNano"
               (case lookup "spans"
                      (case lookup "scopeSpans"
                             (case lookup "resourceSpans" bigJson of
                                  SOME (JArr [rs]) => rs | _ => JNull) of
                          SOME (JArr [ss]) => ss | _ => JNull) of
                    SOME (JArr [sp]) => sp | _ => JNull) of
            SOME (JInt n) => n = nanoStart
          | _ => false)

      val () = section "deterministic seeded sequence"

      (* Same seed -> same TraceId sequence. *)
      val (tidA1, seedA1) = Trace.TraceId.generate 0w99
      val (tidA2, _) = Trace.TraceId.generate seedA1
      val (tidB1, seedB1) = Trace.TraceId.generate 0w99
      val (tidB2, _) = Trace.TraceId.generate seedB1
      val () = checkBool "same seed -> same first TraceId" (true,
        Trace.TraceId.eq (tidA1, tidB1))
      val () = checkBool "same seed -> same second TraceId" (true,
        Trace.TraceId.eq (tidA2, tidB2))
      val () = checkBool "first != second" (true,
        not (Trace.TraceId.eq (tidA1, tidA2)))

      (* Same seed -> same SpanId. *)
      val (sidA, _) = Trace.SpanId.generate 0w7
      val (sidB, _) = Trace.SpanId.generate 0w7
      val () = checkBool "same seed -> same SpanId" (true,
        Trace.SpanId.eq (sidA, sidB))

      (* Tracer determinism: two tracers with the same seed produce the
         same spanId sequence. *)
      val (tt1, ts1) = Trace.startSpan (Trace.init 0w500,
        { name = "a", kind = Trace.Internal, parent = NONE })
      val (tt2, ts2) = Trace.startSpan (Trace.init 0w500,
        { name = "a", kind = Trace.Internal, parent = NONE })
      val () = checkBool "tracer: same seed -> same first spanId" (true,
        Trace.SpanId.eq (ts1, ts2))
      val (_, ts1') = Trace.startSpan (tt1,
        { name = "b", kind = Trace.Internal, parent = NONE })
      val (_, ts2') = Trace.startSpan (tt2,
        { name = "b", kind = Trace.Internal, parent = NONE })
      val () = checkBool "tracer: same seed -> same second spanId" (true,
        Trace.SpanId.eq (ts1', ts2'))

      val () = section "explicit and remote parents"

      fun parentHex (s : Trace.span) =
        case #parentSpanId s of
            SOME p => Trace.SpanId.toHex p
          | NONE => "none"
      fun current t = valOf (Trace.currentSpan t)
      fun sameTrace (a : Trace.span, b : Trace.span) =
        Trace.TraceId.eq (#traceId a, #traceId b)
      fun server parent = { name = "h", kind = Trace.Server, parent = parent }

      val (p1, _) = Trace.startSpan (Trace.init 0w1, server (SOME sid2))
      val () = checkString "startSpan: parent = SOME on an empty stack"
        ("00f067aa0ba902b7", parentHex (current p1))
      (* root > child, then a second child of root while the first is active *)
      val (q1, qRoot) = Trace.startSpan (Trace.init 0w1, server NONE)
      val (q2, _) = Trace.startSpan (q1, server NONE)
      val (q3, _) = Trace.startSpan (q2, server (SOME qRoot))
      val () = checkString "startSpan: parent = SOME overrides the innermost span"
        (Trace.SpanId.toHex qRoot, parentHex (current q3))
      val () = checkBool "startSpan: explicit parent keeps the trace" (true,
        sameTrace (current q3, current q1))
      val (q4, _) = Trace.startSpan (q2, server (SOME sid2))
      val () = checkBool "startSpan: unknown parent stays in the active trace" (true,
        parentHex (current q4) = "00f067aa0ba902b7"
        andalso sameTrace (current q4, current q1))
      val (q5, qDone) = Trace.endSpan (q1, Trace.Ok)
      val (q6, _) = Trace.startSpan (q5, server (SOME (#spanId qDone)))
      val () = checkBool "startSpan: finished parent's trace is continued" (true,
        parentHex (current q6) = Trace.SpanId.toHex qRoot
        andalso sameTrace (current q6, qDone))

      val remote = valOf (Trace.TraceContext.decode
        "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01")
      fun fromRemote t =
        Trace.startSpanFrom (t, { name = "r", kind = Trace.Server, remote = remote })
      val (r1, r1Sid) = fromRemote (Trace.init 0w1)
      val () = checkString "startSpanFrom: continues the remote trace"
        ("4bf92f3577b34da6a3ce929d0e0e4736",
         Trace.TraceId.toHex (#traceId (current r1)))
      val () = checkString "startSpanFrom: remote span is the parent"
        ("00f067aa0ba902b7", parentHex (current r1))
      val () = checkBool "startSpanFrom: clock and start time advance" (true,
        #clock r1 = 1 andalso #startTime (current r1) = 1)
      val (r2, _) = Trace.startSpan (r1, server NONE)
      val () = checkBool "startSpanFrom: local children join the remote trace" (true,
        sameTrace (current r2, current r1)
        andalso parentHex (current r2) = Trace.SpanId.toHex r1Sid)
      val (q7, _) = fromRemote q1
      val () = checkBool "startSpanFrom: ignores the active stack" (true,
        parentHex (current q7) = "00f067aa0ba902b7"
        andalso Trace.TraceId.eq (#traceId (current q7), tid2))
      val (q8, _) = Trace.startSpan (q7, server (SOME qRoot))
      val () = checkBool "startSpan: explicit parent decides between two traces" (true,
        sameTrace (current q8, current q1))

      val () = section "OTLP/JSON encoding of attributes, events and status"

      fun exportOne s =
        case lookup "resourceSpans" (Trace.OtlpExport.toJson [s]) of
            SOME (JArr [rs]) =>
              (case lookup "scopeSpans" rs of
                   SOME (JArr [ss]) =>
                     (case lookup "spans" ss of SOME (JArr [sp]) => sp | _ => JNull)
                 | _ => JNull)
          | _ => JNull
      fun field k s = Option.getOpt (lookup k (exportOne s), JNull)
      fun kv (k, tag, v) = JObj [("key", JStr k), ("value", JObj [(tag, v)])]

      val () = checkJson "attributes are KeyValues in insertion order"
        (JArr [kv ("http.method", "stringValue", JStr "GET"),
               kv ("http.status", "intValue", JInt 200)],
         field "attributes" s1)
      val () = checkJson "no attributes is an empty array" (JArr [], field "attributes" s0)
      val () = checkJson "events in insertion order, with KeyValue attributes"
        (JArr [JObj [("name", JStr "e1"), ("timeUnixNano", JInt 11),
                     ("attributes", JArr [kv ("a", "intValue", JInt 1),
                                          kv ("b", "boolValue", JBool true)])],
               JObj [("name", JStr "e2"), ("timeUnixNano", JInt 12),
                     ("attributes", JArr [])]],
         field "events"
           (Trace.addEvent
              (Trace.addEvent (s0, { name = "e1", time = 11,
                                     attributes = [("a", Trace.AInt 1),
                                                   ("b", Trace.ABool true)] }),
               { name = "e2", time = 12, attributes = [] })))

      val dup = Trace.addAttr (Trace.addAttr (Trace.addAttr
                  (s0, "k", Trace.AInt 1), "other", Trace.AInt 7), "k", Trace.AInt 2)
      val () = checkInt "addAttr: setting a key again replaces it"
        (2, List.length (#attributes dup))
      val () = checkJson "addAttr: the last value wins and others stay"
        (JArr [kv ("other", "intValue", JInt 7), kv ("k", "intValue", JInt 2)],
         field "attributes" dup)

      val () = checkJson "status Unset = code 0" (JObj [("code", JInt 0)], field "status" s0)
      val () = checkJson "status Ok = code 1" (JObj [("code", JInt 1)], field "status" s3)
      val () = checkJson "status Error = code 2 with message"
        (JObj [("code", JInt 2), ("message", JStr "boom")],
         field "status" (Trace.setStatus (s0, Trace.Error "boom")))

      fun realAttr r = field "attributes" (Trace.addAttr (s0, "x", Trace.AReal r))
      fun doubleValue v = JArr [kv ("x", "doubleValue", v)]
      val () = checkJson "NaN attribute" (doubleValue (JStr "NaN"), realAttr (0.0 / 0.0))
      val () = checkJson "Infinity attribute"
        (doubleValue (JStr "Infinity"), realAttr Real.posInf)
      val () = checkJson "-Infinity attribute"
        (doubleValue (JStr "-Infinity"), realAttr Real.negInf)
      val () = checkJson "finite real attribute" (doubleValue (JReal 1.5), realAttr 1.5)

      val () = section "lowercase-only traceparent"

      fun decodes s = Option.isSome (Trace.TraceContext.decode s)
      val () = checkBool "decode rejects uppercase ids" (false,
        decodes "00-4BF92F3577B34DA6A3CE929D0E0E4736-00F067AA0BA902B7-01")
      val () = checkBool "decode rejects one uppercase digit in the traceId" (false,
        decodes "00-4bf92f3577b34da6a3ce929d0e0E4736-00f067aa0ba902b7-01")
      val () = checkBool "decode rejects one uppercase digit in the spanId" (false,
        decodes "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902B7-01")
      val () = checkBool "decode rejects uppercase flags" (false,
        decodes "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-0A")
      val () = checkBool "decode accepts lowercase flags" (true,
        decodes "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-0a")
      val () = checkBool "fromHex still takes any case" (true,
        case Trace.TraceId.fromHex "4BF92F3577B34DA6A3CE929D0E0E4736" of
            SOME t => Trace.TraceId.eq (t, tid2) | NONE => false)

      val () = section "generated ids are never all-zero"

      (* Seeds whose first SplitMix64 output is 0, for a bare SpanId and for the
         SpanId of a tracer's first (root) span. *)
      val () = checkBool "SpanId.generate redraws zero" (false,
        Trace.SpanId.eq (#1 (Trace.SpanId.generate 0wx61C8864680B583EB),
                         Trace.SpanId.zero))
      val () = checkBool "root span id is not zero" (false,
        Trace.SpanId.eq (#2 (Trace.startSpan (Trace.init 0wx896FFC3D35B725CB,
                                              server NONE)),
                         Trace.SpanId.zero))
    in
      ()
    end
end
