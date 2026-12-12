# Checks across the unusual suspects

`reccy.checks` lets operations share observations.
The applications collect evidence and choose which conditions must hold.
See [where each project uses checks](#adoption-and-verification).

The useful common question is **“Do we have enough evidence to proceed with
this operation?”** Preflight asks it before a show. A monitor asks it again
during a show. A restore asks it about a particular copy of the files.
The operation determines what is required and how fresh the evidence must be.

[Findings](#three-cases-that-determine-the-design) · [Project inventory](#project-inventory) · [API](#reccychecks-api) · [Examples](#worked-examples) · [Adoption](#adoption-and-verification)

## Three cases that determine the design

### 1. One missing device, two correct answers

[Recs project readiness](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/runtime/readiness.py#L76) can run before a
daemon exists. It warns about an absent input and fails on an ambiguous
selection. It can still describe the other tracks. Its duration estimate is
uncompressed PCM equivalent, with explicit limitations.

[Recs daemon preflight](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/daemon/preflight.py#L41) expects an installed,
running service. It asks for a snapshot, tries a temporary file and fails on
an offline device. These commands answer different questions. Combining
them into a single mandatory sequence would make offline editing depend on
live equipment.

The [original device check](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/daemon/preflight.py#L156)
filtered out malformed entries. Even `devices = [None]` could pass with
“0 online”. The [current check](https://github.com/rec/recs/blob/b4667437bb3f9053461c379f479b88ae9f52ec86/recs/daemon/preflight.py)
requires a boolean online state for every entry. Invalid snapshots are
unknown. An empty inventory or a known offline device fails. All three
block live preflight.

### 2. A warning can prevent a specific operation

[StreamO](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L202) warns if recs is intentionally paused
or muted. It can also warn when a subscriber already occupies the stereo
pair. [ShowCo's recovery check](https://github.com/rec/showco/blob/4b3dfed03b16a8358788ac75d5e74a81c1bb7710/showco/runtime/twitch.py#L195) needs an idle,
enabled, unmuted, unpaused pair on the same daemon instance.

Both callers now use `streamo.preflight.forwarding_results(inspection)`.
They evaluate forwarding, pause, mute and occupancy from one inspection
per operation. showCo also verifies the daemon token and endpoint before
subscribing. A later recovery attempt needs its own fresh inspection.

### 3. “Skipped” has several meanings

[StreamO's report](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L24) is successful whenever there is
no failure. Its existing JSON and exit status have users. The table below
suggests how a host could interpret each case.

| Existing case | What the caller actually knows | Proposed treatment |
|---|---|---|
| Video disabled for audio-only output | Video is irrelevant | Omit the requirement |
| Recs owns the stream | A local device open is inappropriate | Require forwarding evidence instead |
| Operator omitted an optional device probe | No open was attempted | Skipped |
| Format failed before an open | A prerequisite failed | Preserve the failure and mark the dependent open skipped |
| Provider returned “testing” | A query ran without a definitive answer | Unknown |
| Provider query succeeded | The query worked | Pass the query alone. Delivery remains unverified |

These distinctions are visible in [audio selection](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L90),
[media](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L255) and [provider access](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L427).
Classify at the branch that knows the reason. Never reconstruct it by matching
English messages.

## Project inventory

Original source review of the 17 participating projects on 12 December 2026.
Links point to the local `origin/main` revisions inspected, including where
a working checkout differed. This is a review of code and existing tests.
The last column records recommendations from the review. The adoption
section below describes the changes that landed.

| Project | Evidence already available | Best use of a shared check |
|---|---|---|
| 🧬 arpeg | [Python tuning range](https://github.com/rec/arpeg/blob/4dda703b8a93d5f422aad06406c949053d26b4c8/arpeg/tuning.py#L70) and [Rust preparation](https://github.com/rec/arpeg/blob/4dda703b8a93d5f422aad06406c949053d26b4c8/crates/arpeg-midi/src/tuning.rs#L177) | Report whether the selected notes fit the tuning. Preserve the native preparation errors and avoid checks in the note loop. |
| 💾 baccy | [Destination tests](https://github.com/rec/baccy/blob/8730932e9c0d46f3a4518fb682ba2cad9df2b2de/baccy/destination_checks.py#L10) run SSH `true` or list one S3 key. [Sync tests](https://github.com/rec/baccy/blob/8730932e9c0d46f3a4518fb682ba2cad9df2b2de/test/test_upload_preflight.py#L395) distinguish failed listing from an empty destination. | Report reachability, listing, transfer and verified content separately. A list operation proves no write capability. Scope failures to a destination or file. |
| 🤖 cntrl | [Staging budget](https://github.com/rec/cntrl/blob/4f9a0d13f4a75330a027fd9ea99dc4a491d7bf23/cntrl/browser/backups.py#L1260) accounts for allocation units and directories. [Post-flash verification](https://github.com/rec/cntrl/blob/4f9a0d13f4a75330a027fd9ea99dc4a491d7bf23/cntrl/browser/backups.py#L1063) uses the selected target. | Missing free-space data is unknown. A measured shortfall is failure. Leave the calculation and device protocol in cntrl. |
| 🔌 dvice | [Discovery status](https://github.com/rec/dvice/blob/d9fabcb9f1bbb8577f4507d5ae322618c73322c0/dvice/health.py#L10) includes generation, sequence, timestamp and failure. [Input resolution](https://github.com/rec/dvice/blob/d9fabcb9f1bbb8577f4507d5ae322618c73322c0/dvice/device.py#L16) distinguishes missing and ambiguous matches. | Separate discovery health, a matching device and an actual open. Re-resolve at use time. |
| 🚂 enge | [Effect preparation](https://github.com/rec/enge/blob/79bcd3ddd2f0ee53b8fdbfcba7985ecce31c870a/enge/effects.py#L2110) checks sample rate, graph topology, transport and tempo requirements. | Report the result of actual preparation for the chosen graph and rate. A declared processor alone proves little. |
| 〰️ enveLFO | [Patch initialization](https://github.com/rec/envelfo/blob/4291a5730179f29d48c7e4fc934c72799c03a49f/envelfo/patch.py#L167) [validates bindings](https://github.com/rec/envelfo/blob/4291a5730179f29d48c7e4fc934c72799c03a49f/envelfo/patch.py#L379), input uniqueness and event ports. | Translate a preparation error once at the host boundary. Keep per-sample execution free of report objects. |
| 🧚 lyte | [Interactive verification](https://github.com/rec/lyte/blob/fdb2fa155cd1148468a4590ca52014b6cdcccccc/lyte/output_diagnostics.py#L126) sends real output. [Operator responses](https://github.com/rec/lyte/blob/fdb2fa155cd1148468a4590ca52014b6cdcccccc/lyte/output_diagnostics.py#L456) can be yes, no or unanswered. | A shown demo with no answer is unknown. Preserve operator confirmation separately from packet transmission. |
| 🐶 middy | [MonitorReport](https://github.com/rec/middy/blob/a184f4aef7daf22b7089f2af9ea84eb40462c7c2/crates/middy/src/inspection.rs#L507) distinguishes filtered messages, diagnostics, transport drops and interruption. | Evaluate changes in counters over a known interval. Silence alone cannot show that a port failed. Keep the Rust data model. |
| 🟥 reccy | [Service status](https://github.com/rec/reccy/blob/2ff5f1aae7034dc1834b41568adf1f979d07fa0e/reccy/services/models.py#L122) has nullable running state. [Package verification](https://github.com/rec/reccy/blob/2ff5f1aae7034dc1834b41568adf1f979d07fa0e/reccy/runtime/asset_sets.py#L106) aggregates labelled failures. | Provide the assessment API and reuse these sources. Keep typed exceptions and member identities available to recovery code. |
| 🎙 recs | [Project inspection](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/runtime/readiness.py#L52), [daemon preflight](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/daemon/preflight.py#L24) and [recording verification](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/recording/session_record_check.py#L31) have different outputs. | Reuse observations across three operations. A sealed session can still have unresolved audio placement. |
| 🍃 safaz | [Compile and export results](https://github.com/rec/safaz/blob/b9ab813a18e137ca4b275cad45de3368dddd130d/safaz/model.py#L37) retain unsupported features and locations. | Distinguish incomplete conversion from absence of a usable instrument. Preserve the opcode locations for repair. |
| 🎪 showCo | [Readiness](https://github.com/rec/showco/blob/4b3dfed03b16a8358788ac75d5e74a81c1bb7710/showco/runtime/readiness.py#L6) combines snapshots and enabled services. [Incidents](https://github.com/rec/showco/blob/4b3dfed03b16a8358788ac75d5e74a81c1bb7710/showco/runtime/incidents.py#L43) retain transitions and acknowledgements. | Own show requirements, freshness and operator action. Keep fault history outside a one-shot report. |
| 🖼️ slyde | [Check and probe commands](https://github.com/rec/slyde/blob/e67fb76b4318308e8826368ace1e2468244494d8/slyde/cli.py#L26) distinguish local validation, [decoder exercise](https://github.com/rec/slyde/blob/e67fb76b4318308e8826368ace1e2468244494d8/slyde/probe.py#L26) and [audio output](https://github.com/rec/slyde/blob/e67fb76b4318308e8826368ace1e2468244494d8/slyde/probe.py#L129). | A score check can run without a window. An output test requires deliberate playback. |
| 🚰 streamO | [Preflight](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L75) already collects named checks for audio, media, storage, display, encoders and provider access. | Best starting point for the result vocabulary. Preserve the existing CLI and RPC contract. |
| 🎄 tinkly | [Discovery](https://github.com/rec/tinkly/blob/07d28a2a14ebc031cd8d5d64e60724dca4ffc6aa/tinkly/discovery.py#L48) broadcasts, waits for replies and propagates malformed packets and socket errors. | Report “no response in this scan” separately from “scan failed”. The installation decides which devices were expected. |
| 🎶 tuney | [Audio diagnostics](https://github.com/rec/tuney/blob/3e6786033f4108890d8d7a1f3d6a4609468e174c/tuney/audio/diagnostics.py#L6) keep a bounded status history and cumulative count. Reading errors with `take_errors()` drains them. | Observe a snapshot from the current owner. A dashboard that drains the queue can hide errors from the UI. |
| 🛸 uFor | [Library diagnostics](https://github.com/rec/ufor/blob/4b38c0bb30fe0fcf9ac28ed781204fe3e072e9fa/ufor/library.py#L27) retain blocked, pending and rejected states plus fields and cycles. [Contributions](https://github.com/rec/ufor/blob/4b38c0bb30fe0fcf9ac28ed781204fe3e072e9fa/ufor/contribution.py#L67) identify host runs and external dependencies. | Preserve resolution reasons and run identity. A portable declaration cannot establish local file availability. |

### Where the shared code belongs

Reccy already has the lowest-level evidence needed by several hosts. A
[resource claim](https://github.com/rec/reccy/blob/2ff5f1aae7034dc1834b41568adf1f979d07fa0e/reccy/runtime/claims.py#L25) can create a directory and open
a file. A [package verifier](https://github.com/rec/reccy/blob/2ff5f1aae7034dc1834b41568adf1f979d07fa0e/reccy/runtime/asset_sets.py#L106) reads actual
contents. Neither should run merely because a UI asks for status.

The [dependency inventory](suspects-dependencies.md) also argues for adapters
in consumers. Arpeg, dvice, enveLFO and tinkly list reccy for development
rather than as a direct Python runtime requirement. Keep those libraries
and the native Rust implementations independent. For example, lyte can turn
a tinkly scan into a check without adding any import to tinkly.

## `reccy.checks` API

A check is an ordinary function in the application. The
[shared module](https://github.com/rec/reccy/blob/56b5cf8ad4922d197fe160e9ee9522126c72a8e5/reccy/checks.py)
defines three types.

| Type | What it tells you |
|---|---|
| `Outcome` | Whether the condition passed, failed, remains unknown or was skipped. |
| `Result(key=..., outcome=..., detail=...)` | What one check found and why. |
| `Report(results=..., required=...)` | Whether one operation can proceed with these results. |

Name a key after a **positive proposition**, such as
`unmuted` for one selected forwarding pair. Use a stable configured
identity for repeated subjects. Never use a display label,
changing PortAudio index or a message as the join key. Keys are local to
one report. A host combining two runs must keep them separate, even
when they use identical keys.

Keep measured values in their existing typed objects. For example, cntrl
knows the byte counts and allocation units. It evaluates the proposition
“this deployment fits” and supplies a short explanation. A different
deployment requires a new evaluation. Avoid a bag of untyped metrics or
a second unit system in reccy.

### Contract

| Provider outcome | Meaning | Required | Advisory |
|---|---|---|---|
| `passed` | Evidence establishes the proposition | Ready | Ready |
| `failed` | Evidence contradicts it | Blocked | Warning |
| `unknown` | Evidence is absent, stale, invalid or inconclusive | Blocked | Warning |
| `skipped` | The applicable check was deliberately left unperformed | Blocked | Warning |

`report.failures` contains every required result that did not pass.
`report.warnings` contains every other result that did not pass.
`report.ok` is true when there are no failures. A blocked report can
still carry warnings.

1. Choose `required` keys from the operation's configuration before
   collecting results. Deriving them from discovery hides missing devices.
2. Supply only relevant results. Every supplied key outside `required`
   is advisory. To draw attention to a missing advisory check, supply an
   explicit `unknown` result. An omitted advisory check leaves no trace.
3. Results retain input order. For each missing required key the report
   appends an `unknown` result with detail `No result supplied`, in the
   order of `required`. The caller's list stays unchanged.
4. Either list may be empty. An advisory inspection uses `required=[]`.
   Both lists empty, repeated keys within either list, empty keys and
   empty details are validation errors.
5. JSON stores only `results` and `required`. The three properties are
   derived. Treat the lists as snapshots because freezing a Pydantic
   model leaves its lists mutable.

The host interprets expected errors and lets unexpected exceptions propagate.
A timeout inspecting a microphone leaves its presence unknown. A timeout
measuring “responded within two seconds” fails that condition.

## Worked examples

### Same observation, two policies

Suppose a recs inspection found forwarding enabled, idle and unpaused,
but the selected input was muted. Given that `inspection`, the following
code evaluates both policies without opening a device.

```python
from reccy.checks import Report
from streamo.preflight import forwarding_results

snapshot = forwarding_results(inspection)
preflight = Report(results=snapshot, required=["enabled"])
recovery = Report(
    results=snapshot, required=["enabled", "idle", "unmuted", "unpaused"]
)

assert preflight.ok and [r.key for r in preflight.warnings] == ["unmuted"]
assert not recovery.ok and recovery.failures == preflight.warnings
```

streamO treats a pause, mute or existing subscription as a warning when
forwarding is enabled. Otherwise it requires an idle pair.
showCo always requires all four conditions for recovery.

### Preparing a show

This illustrative report uses one configured recorder, a stereo forwarding
pair, an optional lighting installation and a broadcast provider.

| Proposition | Evidence | Required | Effect |
|---|---|---|---|
| Recorder service running | Passed, current daemon instance observed | Yes | Ready |
| Selected mixer online | Unknown, discovery worker restarting | Yes | Blocked |
| Selected stereo pair unmuted | Failed, intentionally muted | Yes | Blocked |
| Lighting controller responded | Failed, no response during completed scan | No | Warning |
| Provider health query succeeded | Skipped, remote probe not requested | No | Warning |

ShowCo should lead with the unavailable mixer evidence and the muted pair.
For a recording-only show it would omit both broadcast checks from both lists.
When discovery recovers, only evidence from the current worker and selected
device should clear the mixer problem. A previous successful scan cannot do so.

### Preserving a performance

For baccy, build the expected file list from the contribution and manifest
before examining the destination. If three members are declared and two
verify, the absent third result blocks a complete verification. A measured
digest mismatch is a failure even at the same byte length.
[Existing sync tests](https://github.com/rec/baccy/blob/8730932e9c0d46f3a4518fb682ba2cad9df2b2de/test/test_upload_preflight.py#L647) exercise
that distinction.

An external live input can be acceptable for preserving a captured show
and block self-contained replay. Keep the two reports separate.
[Recs verification](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/recording/session_record_check.py#L31) supplies
session-specific evidence. [Reccy verification](https://github.com/rec/reccy/blob/2ff5f1aae7034dc1834b41568adf1f979d07fa0e/reccy/runtime/asset_sets.py#L106)
supplies member integrity. Neither proves reproducibility on its own.

## Execution and lifecycle

| Cost or effect | Examples | Owner's rule |
|---|---|---|
| Inspect existing state | ShowCo service snapshots, dvice generations, middy counters | Read once per snapshot. Keep the original timestamp and instance. |
| Read or compute | Score validation, media decoding, hashing, graph preparation | Schedule outside audio callbacks. Reuse an already prepared result for the same inputs. |
| Touch local storage | Recs writeability test, streamO temporary storage test | Declare that the check creates a temporary file. Keep it out of passive status polling. |
| Contact another system | Tinkly discovery, baccy destination probes, provider health | Use the host's explicit controls and deadlines. StreamO's [remote option](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L48) may refresh credentials. |
| Exercise hardware or request human judgement | Open an input, play a diagnostic tone, send lighting patterns | Require deliberate invocation. Never escalate automatically from inspection to an active test. |

**Freshness.** Reports refer to one host-selected snapshot. If the device
generation, daemon token, score digest, target or relevant configuration
changes, discard affected evidence. The host chooses a useful age limit and
uses a monotonic clock for local deadlines. Recheck critical conditions at
the point of use. A positive result reserves no device or disk space.

**Platform differences.** Keep operating-system paths, device discovery
and service transports in the host. A missing capability on one platform
can make a requested operation impossible. An unavailable diagnostic on
that platform leaves the capability unknown. Neither warrants silently
dropping the requirement. Exercise both cases with supplied snapshots
on macOS, Linux and Windows.

**Monitoring.** Polling, incident deduplication and acknowledgement stay
with [showCo](https://github.com/rec/showco/blob/4b3dfed03b16a8358788ac75d5e74a81c1bb7710/showco/runtime/incidents.py#L43). Record meaningful changes
and recoveries once, retaining the subject and run. Use [uFor observations](https://github.com/rec/ufor/blob/4b38c0bb30fe0fcf9ac28ed781204fe3e072e9fa/ufor/observations.py#L14)
for native elapsed coordinates and [measured anchors](https://github.com/rec/ufor/blob/4b38c0bb30fe0fcf9ac28ed781204fe3e072e9fa/ufor/contribution.py#L32)
when combining clocks. A delayed poll is evidence of when a change was
observed, which may be later than the change itself.

**Presentation.** Put blocking items first in an operator view and keep
original order within each group. Providers supply safe, concise detail.
Do not pass through arbitrary exception text, URLs, credentials or entire
configuration objects. Keep structured library cycles, unsupported SFZ
locations and per-file errors in their original reports. Existing host
renderers know how to present those details. Defer a general renderer until
two consumers need the same presentation.

## Adoption and verification

The [reccy tests](https://github.com/rec/reccy/blob/56b5cf8ad4922d197fe160e9ee9522126c72a8e5/test/test_checks.py)
cover all eight combinations above, missing results, duplicates, empty
reports, ordering and JSON round trips.

The following table covers the 17 participating projects. The links lead to the
Python code that uses the shared types. arpeg uses its development tools.
dvice, enveLFO and tinkly keep their runtime dependencies unchanged.
nmr remains deferred.

| Project | Where checks run | What the result means |
|---|---|---|
| arpeg | [Performance tool](https://github.com/rec/arpeg/blob/5cfe8076cf5a57729d206c7c2f70535db4a431d1/tools/check_performance.py) | `tuning_report` checks selected notes. The load test evaluates ownership, balanced releases and buffer exhaustion after timing ends. |
| baccy | [Destination probes](https://github.com/rec/baccy/blob/52f7c32577c27c60472c3a964c2bf7a8e18e62a7/baccy/destination_checks.py) | `destination_report` tests each distinct destination. An SSH process timeout is inconclusive. An installation with no destinations performs no tests. |
| cntrl | [Deployment budget](https://github.com/rec/cntrl/blob/596f76c0737b8108f866acf144f0f6afe30a41ac/cntrl/browser/backups.py) | `deployment_space_result` separates missing measurements from insufficient space. Both block deployment. |
| dvice | [Recorder device lifecycle](https://github.com/rec/recs/blob/7eb7132311171b9ed8c9be49aa7cb6e6d08cdca8/recs/runtime/device_lifecycle.py) | `discovery_result` distinguishes a completed empty scan from a failed or unfinished scan. Only completed scans update device presence. |
| enge and enveLFO | [Effect preparation](https://github.com/rec/enge/blob/d5fce9af255b73db5fdada127b3c0b030486dc50/enge/effects.py) | `preparation_report` is an explicit diagnostic. It prepares the effect graph and then the modulation graph. A failed first step skips the second. |
| lyte | [Output diagnostics](https://github.com/rec/lyte/blob/2fa01edd89929bd5d7b3fe98a8d3ee66822091fa/lyte/output_diagnostics.py) | A demonstration without an operator vote remains unknown. |
| middy | [Python monitor](https://github.com/rec/middy/blob/3a42f10e65f522cc394b67d809f9b59032447518/middy/_monitor.py) | `monitor_checks` examines drops, diagnostics and timestamp regressions after monitoring. Filtering leaves the result alone. |
| reccy | [Package verification](https://github.com/rec/reccy/blob/e6a447d1d3ce943cc6092abb54f34351998ba3a6/reccy/runtime/asset_sets.py) | `package_results` yields each member's outcome. `verify_package` still raises labelled failures. |
| recs | [Daemon preflight](https://github.com/rec/recs/blob/7eb7132311171b9ed8c9be49aa7cb6e6d08cdca8/recs/daemon/preflight.py) and [project readiness](https://github.com/rec/recs/blob/7eb7132311171b9ed8c9be49aa7cb6e6d08cdca8/recs/runtime/readiness.py) | Daemon preflight requires all five checks. Offline selection can warn about a missing input while rejecting an ambiguous one. |
| safaz | [Conversion results](https://github.com/rec/safaz/blob/a858b1618929d1363d8a8ebd398b5579a9349b9d/safaz/model.py) | `SfzCompileResult.readiness()` requires an instrument. Unsupported features warn and retain their original locations. |
| showCo and streamO | [Recovery](https://github.com/rec/showco/blob/786029725cefe7f5efaf4324571baed4d38a4e0c/showco/runtime/twitch.py) and [preflight](https://github.com/rec/streamo/blob/e137a4ce3f97859174fe3ebf48c8575d9c04570e/streamo/preflight.py) | Both use the same forwarding results. The example above shows why their policies differ. |
| slyde | [Media probe](https://github.com/rec/slyde/blob/2793069aeb1c0f2a3fc0b6cf655e7034e88c14a8/slyde/probe.py) | A missing frame is unknown. A frame outside its seek window fails. |
| tinkly | [Discovery in lyte](https://github.com/rec/lyte/blob/2fa01edd89929bd5d7b3fe98a8d3ee66822091fa/lyte/twinkly/realtime.py) | `discovery_attempt` distinguishes a socket error from a completed scan with no replies. |
| tuney | [Playback diagnostics](https://github.com/rec/tuney/blob/4c8ad657c802a84fa6eece87fc3f653572ec77ee/tuney/audio/diagnostics.py) | `playback_report()` checks pending callback errors without draining notifications. The cumulative status count is advisory. |
| uFor | [Score library](https://github.com/rec/ufor/blob/31fbbc4627c0c1b94164e60dabf9834706f31745/ufor/library.py) | `Library.readiness(required)` takes library and address keys such as `local:/song.toml`. Other entries remain advisory. |

The [streamO tests](https://github.com/rec/streamo/blob/e137a4ce3f97859174fe3ebf48c8575d9c04570e/test/test_recs_input.py)
check that inspection never subscribes. The [showCo tests](https://github.com/rec/showco/blob/786029725cefe7f5efaf4324571baed4d38a4e0c/test/test_twitch.py)
check that a muted pair blocks subscription. The [recs tests](https://github.com/rec/recs/blob/7eb7132311171b9ed8c9be49aa7cb6e6d08cdca8/test/daemon/test_preflight.py)
cover an offline device, an empty inventory and malformed snapshots.
Existing host commands retain their own output and exit conventions.
