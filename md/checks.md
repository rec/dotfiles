# Checks across the unusual suspects

Put a small set of result types and one assessment function
in `reccy.checks`. Start with recs, streamO and showCo. Keep the actual checks
as ordinary functions in the applications that know how to perform them.

The useful common question is **“Do we have enough evidence to proceed with
this operation?”** Preflight asks it before a show. A monitor asks it again
during a show. A restore asks it about a particular copy of the files.
The operation determines what is required and how fresh the evidence must be.

[Findings](#three-cases-that-determine-the-design) · [Project inventory](#project-inventory) · [Proposed API](#proposed-reccychecks-api) · [Examples](#worked-examples) · [Adoption](#adoption-and-verification)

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

There is also a concrete defect worth fixing. [The device check](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/daemon/preflight.py#L156)
rejects an empty list, then filters out non-dictionaries. A snapshot with
`devices = [None]` reaches the success branch with “0 online”. A mixture
of valid and malformed entries can hide an input. Validate the entire list
at the snapshot boundary. Report unreadable evidence as unknown and block
a required live capture. Keep the legitimate empty-list failure separate.

### 2. A warning can prevent a specific operation

[StreamO](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L202) warns if recs is intentionally paused
or muted. It can also warn when a subscriber already occupies the stereo
pair. [ShowCo's recovery check](https://github.com/rec/showco/blob/4b3dfed03b16a8358788ac75d5e74a81c1bb7710/showco/runtime/twitch.py#L195) needs an idle,
enabled, unmuted, unpaused pair on the same daemon instance. It already calls
streamO's media and encoder checks, then repeats parts of the inspection.

Extract the interpretation of **one** `RecsConnection.inspect()` result
within streamO. Preserve distinct facts about instance, forwarding, mute,
pause and occupancy. ShowCo can reuse those facts and retain its instance
token and recovery checks. A prose warning loses the distinction between an
intentional mute and another subscriber. A second inspection can observe a
different daemon.

### 3. “Skipped” has several meanings

[StreamO's report](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L24) is successful whenever there is
no failure. Its existing JSON and exit status have users. The new assessment
needs more information than that boolean.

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

Source review of the 17 participating projects on 12 December 2026.
Links point to the local `origin/main` revisions inspected, including where
a working checkout differed. This is a review of code and existing tests.
No applications, probes, devices or live services were run.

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
| 🎙 recs | [Project inspection](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/runtime/readiness.py#L52), [daemon preflight](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/daemon/preflight.py#L24) and [recording verification](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/recording/session_record_check.py#L31) have different outputs. | Share assessments across three operations. A sealed session can still have unresolved audio placement. |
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

## Proposed `reccy.checks` API

Start with one Python module. A check is an ordinary function with typed
arguments owned by the provider. It answers a specific question. A result
records its answer. A requirement names an answer the caller expects, with
a policy for proceeding. A report evaluates one operation against one
snapshot. No registry, base class, scheduler or prescribed probe signature
is needed.

### Public surface

Proposed signatures and fields, shown as a Python interface sketch. There is
no implementation in this change.

```python
from enum import StrEnum, auto

from pydantic import BaseModel, Field


class Outcome(StrEnum):
    passed = auto()
    failed = auto()
    unknown = auto()
    skipped = auto()


class Decision(StrEnum):
    ready = auto()
    warning = auto()
    blocked = auto()


class Result(BaseModel, frozen=True, extra="forbid"):
    key: str = Field(min_length=1)
    outcome: Outcome
    detail: str = Field(min_length=1)


class Requirement(BaseModel, frozen=True, extra="forbid"):
    key: str = Field(min_length=1)
    required: bool = Field(strict=True)


class Assessment(BaseModel, frozen=True, extra="forbid"):
    requirement: Requirement
    result: Result

    @property
    def decision(self) -> Decision: ...


class Report(BaseModel, frozen=True, extra="forbid"):
    assessments: list[Assessment] = Field(min_length=1)

    @property
    def decision(self) -> Decision: ...


def assess(
    requirements: list[Requirement], results: list[Result]
) -> Report: ...
```

Name a key after a **positive proposition**, such as
`recs.capture.main.online` or `streamo.forwarding.unmuted`. Use a stable
configured identity for repeated subjects. Never use a display label,
changing PortAudio index or a message as the join key. Keys are local to
one assessment. A host combining two runs must keep them separate, even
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

A warning is a consequence of this operation's policy. A blocked report
can therefore say exactly which facts
are negative and which still need verification.

1. Select the requirements for the operation **before** collecting results.
   For a disabled feature omit its requirements. Never drop a required
   device because discovery did not return it.
2. Reject an empty requirements list or duplicate keys on either side with
   `ValueError`. Duplicates usually mean two devices have been conflated.
   Extra results with distinct keys are allowed so a single snapshot can
   serve multiple operations. They do not appear in the report.
3. Walk in requirement order. For an absent key supply an `unknown` result
   with the same key and detail `No result supplied`. Never silently discard
   an expected check. Keep an explicit skipped result and its reason.
4. An assessment must validate that both keys match. A report must reject
   repeated assessment keys, including on direct model validation.
   Compute the overall decision by precedence, blocked before warning
   before ready. Never sort enum strings to infer severity.
5. The proposed properties are derived, without redundant serialized flags.
   Pydantic JSON round trips must preserve the evidence and recompute the
   decision. Frozen models with list fields are only shallowly frozen.
   Build a fresh assessment list and treat published reports as snapshots.
6. Keep unexpected exceptions visible. The host converts expected failures
   at the boundary where it understands them. A timeout inspecting a
   microphone makes its presence unknown. A timeout directly measuring
   “responded within two seconds” fails that specific requirement.

This API deliberately has no independent `ok` switch. A caller that allows
warnings proceeds when `report.decision != Decision.blocked`. A stricter
operation should declare the relevant checks required. Existing command
exit codes and protocols retain their documented meanings.

## Worked examples

### Same observation, two policies

Suppose the recs source is intentionally muted. The provider has already
inspected it. This example uses one configured forwarding pair. The host
passes the inspected mute flag to a pure function. Here `None` means the
inspection could not establish the mute state.

```python
from reccy.checks import Outcome, Requirement, Result, assess

def check_unmuted(muted: bool | None) -> Result:
    key = "streamo.forwarding.unmuted"
    if muted is None:
        return Result(key=key, outcome=Outcome.unknown, detail="No mute state")
    return Result(
        key=key,
        outcome=Outcome.failed if muted else Outcome.passed,
        detail="Recs input is muted" if muted else "Recs input is unmuted",
    )


key = "streamo.forwarding.unmuted"
snapshot = [check_unmuted(True)]
inspection = assess([Requirement(key=key, required=False)], snapshot)
recovery = assess([Requirement(key=key, required=True)], snapshot)
```

The key in each requirement comes from the operation's expected inputs.
Deriving it from the returned results would hide missing checks.
For this one requirement, `inspection.decision` is `warning` and
`recovery.decision` is `blocked`.
No second RPC, hardware probe or string parsing occurs. An unavailable
snapshot would produce `unknown`, leaving the operator with a different
remedy.

### Preparing a show

This illustrative report uses one configured recorder, a stereo forwarding
pair, an optional lighting installation and a broadcast provider.

| Proposition | Evidence | Required | Decision |
|---|---|---|---|
| Recorder service running | Passed, current daemon instance observed | Yes | Ready |
| Selected mixer online | Unknown, discovery worker restarting | Yes | Blocked |
| Selected stereo pair unmuted | Failed, intentionally muted | Yes | Blocked |
| Lighting controller responded | Failed, no response during completed scan | No | Warning |
| Provider health query succeeded | Skipped, remote probe not requested | No | Warning |

ShowCo should lead with the unavailable mixer evidence and the muted pair.
For a recording-only show it would omit the two broadcast requirements.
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
and block self-contained replay. Keep the two assessments separate.
[Recs verification](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/recs/recording/session_record_check.py#L31) supplies
session-specific evidence. [Reccy verification](https://github.com/rec/reccy/blob/2ff5f1aae7034dc1834b41568adf1f979d07fa0e/reccy/runtime/asset_sets.py#L106)
supplies member integrity. Neither proves reproducibility on its own.

## Execution and lifecycle

| Cost or effect | Examples | Owner's rule |
|---|---|---|
| Inspect existing state | ShowCo service snapshots, dvice generations, middy counters | Read once per assessment. Keep the original timestamp and instance. |
| Read or compute | Score validation, media decoding, hashing, graph preparation | Schedule outside audio callbacks. Reuse an already prepared result for the same inputs. |
| Touch local storage | Recs writeability test, streamO temporary storage test | Declare that the check creates a temporary file. Keep it out of passive status polling. |
| Contact another system | Tinkly discovery, baccy destination probes, provider health | Use the host's explicit controls and deadlines. StreamO's [remote option](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/streamo/preflight.py#L48) may refresh credentials. |
| Exercise hardware or request human judgement | Open an input, play a diagnostic tone, send lighting patterns | Require deliberate invocation. Never escalate automatically from inspection to an active test. |

**Freshness.** Assessments refer to one host-selected snapshot. If the device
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

1. **Prove the policy with recs and streamO.** Implement the proposed module
   in reccy with table-driven tests covering the eight cells above, missing
   and extra results, duplicate and mismatched keys, empty requirements,
   stable order and JSON round trips. Test the malformed recs list alongside
   the [offline-device case](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/test/daemon/test_preflight.py#L67).
2. **Preserve each command's contract.** Keep recs project inspection and
   daemon preflight separate. Check [warning and failure behaviour](https://github.com/rec/recs/blob/092797963c5f27862425d5cd85d65f2a97e752fc/test/runtime/test_readiness.py#L28).
   Retain streamO's `pass/fail/warning/skipped` wire strings and `ok`
   semantics. Test [CLI/RPC equality and redaction](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/test/test_preflight.py#L217)
   and [no subscription during inspection](https://github.com/rec/streamo/blob/fdaed4f03da36a8b6f480b03b847e6a419756edf/test/test_recs_input.py#L202).
   Generate old and new views from the same observation at the source.
3. **Use showCo as the first cross-project consumer.** Compare existing
   [readiness results](https://github.com/rec/showco/blob/4b3dfed03b16a8358788ac75d5e74a81c1bb7710/test/test_readiness.py#L9) with assessments
   for disabled services, missing snapshots, muted forwarding, a replaced
   daemon and a stale device generation. Confirm the inspection is performed
   once. Preserve the stricter recovery gate and its operator messages.
4. **Try the same API on baccy before expanding it.** Verify that a failed
   destination remains distinct from an empty one and that independent
   sessions still proceed. A global blocked summary must not accidentally
   replace [per-session execution policy](https://github.com/rec/baccy/blob/8730932e9c0d46f3a4518fb682ba2cad9df2b2de/test/test_upload_preflight.py#L164).
5. **Stop if the shared layer only renames booleans.** The adoption test is
   whether two hosts can reuse one observation, explain an unknown result
   and preserve their existing decisions without copying a probe. Leave
   internal validators, rendering loops and standalone diagnostics alone
   where there is no second consumer.

### Additional work beyond the prompt

None. This document proposes an API and identifies a recs defect.
Implementation and changes to existing commands are separate work.
