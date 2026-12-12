# The unusual suspects: portable scores and effects

Regenerate both reports with `uv run --no-sync bin/suspects.py` in dotfiles.
See the [revision table](suspects-dependencies.md#snapshot-and-affected-consumers) for the local origin/main snapshots.

## Checked examples

These runs used the revisions below. Regenerating the source tables
does not rerun them. See [the commands](suspects-conformance.md) to
repeat a check and record the revisions printed by pytest.

| Source reference | Passing example | Tested revisions | Known limitation |
|---|---|---|---|
| [arpeg/ports.py](https://github.com/rec/arpeg/blob/c7b94fe0/arpeg/ports.py) | [Fifth, transposition and register limits](../conformance/tuning.py) | tuney `7ff601c3`, arpeg `c7b94fe0`, middy `145a4808`, ufor `71db4e42`, reccy `7aef624a` | Two periods and a single upper boundary. No hardware tuning. |
| [safaz/model.py](https://github.com/rec/safaz/blob/aa3b9c2f/safaz/model.py) | [SFZ warning, overlapping attacks and oldest release](../conformance/controller.py) | cntrl `72d2da03`, safaz `aa3b9c2f`, middy `145a4808`, enge `eb72a28`, envelfo `1395d15a`, ufor `df97aa73`, baccy `890aa66c`, reccy `7aef624a` | One synthetic region. The ignored opcode makes the import incomplete. |
| [enge/effects.py](https://github.com/rec/enge/blob/eb72a28/enge/effects.py) | [Modulated gain across release](../conformance/controller.py) | cntrl `72d2da03`, safaz `aa3b9c2f`, middy `145a4808`, enge `eb72a28`, envelfo `1395d15a`, ufor `df97aa73`, baccy `890aa66c`, reccy `7aef624a` | One modulation route. Other processors may retain different state. |
| [enge/delivery.py](https://github.com/rec/enge/blob/eb72a28/enge/delivery.py) | [Archived render and delivery measurements](../conformance/controller.py) | cntrl `72d2da03`, safaz `aa3b9c2f`, middy `145a4808`, enge `eb72a28`, envelfo `1395d15a`, ufor `df97aa73`, baccy `890aa66c`, reccy `7aef624a` | Peak and loudness alone cannot establish waveform equality. |

## Score consumers

Each link shows one example. Author means a constructor call.
Other columns group uFor type references by enclosing function name.
Annotations count. Generic dispatch, indirect imports and native code
can be missed. A blank means no matching evidence. These are leads for
conformance checks. They do not prove runtime support.

| uFor type | Author | Read | Prepare | Render | Export | Other |
|---|---|---|---|---|---|---|
| AnimationScore |  |  | [lyte](https://github.com/rec/lyte/blob/89b9ebfdb2cd500ece48f4764e0cb352aa1af000/lyte/authoring.py#L448) | [lyte](https://github.com/rec/lyte/blob/89b9ebfdb2cd500ece48f4764e0cb352aa1af000/lyte/rendering.py#L247) |  | [lyte](https://github.com/rec/lyte/blob/89b9ebfdb2cd500ece48f4764e0cb352aa1af000/lyte/authoring.py#L715) |
| ArpeggiatorScore | [arpeg](https://github.com/rec/arpeg/blob/e4eb777a9d6d2841f05d80fccd63851d405be3dc/arpeg/live.py#L136) | [arpeg](https://github.com/rec/arpeg/blob/e4eb777a9d6d2841f05d80fccd63851d405be3dc/arpeg/profile.py#L9) |  | [arpeg](https://github.com/rec/arpeg/blob/e4eb777a9d6d2841f05d80fccd63851d405be3dc/arpeg/held.py#L25) |  | [arpeg](https://github.com/rec/arpeg/blob/e4eb777a9d6d2841f05d80fccd63851d405be3dc/arpeg/live.py#L66) |
| ArrangementScore | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/composition.py#L306) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/nested.py#L27) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/composition.py#L174) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/track_handoff.py#L141) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/session.py#L91) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/commands.py#L74) |
| AutomationScore | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/generation.py#L316) |  |  |  |  | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/automation.py#L10) |
| BindingScore |  |  |  |  |  |  |
| BroadcastScore |  |  |  |  |  | [baccy](https://github.com/rec/baccy/blob/44907d718f38482d05737312159143af3260f81c/baccy/performance.py#L330) |
| EnvelfoScore |  |  |  |  |  |  |
| FixtureScore |  |  |  |  |  |  |
| ModularScore |  |  |  | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/modular.py#L198) |  | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/modular.py#L40) |
| OscillatorScore |  |  |  |  |  |  |
| PerformanceBindingScore | [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/compiler.py#L1479) |  |  |  | [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/exporter.py#L158) | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/performance.py#L32), [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/compiler.py#L1434) |
| PresetScore | [lyte](https://github.com/rec/lyte/blob/89b9ebfdb2cd500ece48f4764e0cb352aa1af000/lyte/authoring.py#L198) |  |  |  |  | [lyte](https://github.com/rec/lyte/blob/89b9ebfdb2cd500ece48f4764e0cb352aa1af000/lyte/authoring.py#L597) |
| RecordingScore | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/composition_resources.py#L103) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/nested.py#L30) | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/nested.py#L82) |  | [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/edit/inputs.py#L147) | [baccy](https://github.com/rec/baccy/blob/44907d718f38482d05737312159143af3260f81c/baccy/performance.py#L188), [recs](https://github.com/rec/recs/blob/ccd1ba12eb731346c85aab1782d57bb45154adfd/recs/audio/playback.py#L213) |
| SampleInstrumentScore |  |  | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/presets.py#L22), [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/compiler.py#L780) | [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/exporter.py#L2363) | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/measurement.py#L70), [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/effect_buses.py#L203) | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/performance.py#L33), [safaz](https://github.com/rec/safaz/blob/aa3b9c2fd5886697397fb4cdb620065d98364685/safaz/exporter.py#L722) |
| ScaleScore |  |  |  |  |  |  |
| SequenceScore |  |  |  |  |  |  |
| SlideshowScore |  | [slyde](https://github.com/rec/slyde/blob/d26c89f3aee339cc9bba0aca752276ed14954134/slyde/assets.py#L25) | [slyde](https://github.com/rec/slyde/blob/d26c89f3aee339cc9bba0aca752276ed14954134/slyde/captions.py#L45) |  |  | [slyde](https://github.com/rec/slyde/blob/d26c89f3aee339cc9bba0aca752276ed14954134/slyde/media.py#L34) |
| SynthInstrumentScore |  |  | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/fm.py#L639) | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/render.py#L410) |  | [enge](https://github.com/rec/enge/blob/349d67c67de8d7079692899ced696956dc836d23/enge/additive.py#L45) |
| TuningScore |  |  |  |  |  |  |

## Audio processors

Every row comes from uFor’s Processor union. Preparation and Python columns
show explicit class references in enge’s prepare and _processor_frame.
Rust lists native_live_graph IDs matched to process_nodes arms. State shows
class references in effect_snapshot.py or restore. Automation shows special
validation in uFor’s validate_parameter, including restrictions. Generic
handling may apply to blank cells. Check actual controls before use.

| Processor | Preparation | Python | Rust | State | Automation |
|---|---|---|---|---|---|
| AutoPan |  | specific | 32 | specific |  |
| Bitcrusher |  | specific | 20 | specific | specific |
| CapturedBuffer | specific | specific | 27 | specific | specific |
| ChannelMatrix |  | specific | 11 |  | specific |
| ClickReducer |  | specific | 43 | specific |  |
| Compressor |  | specific | 7 |  | specific |
| Convolution |  | specific | 19 | specific | specific |
| Crossfader |  | specific | 13 (default arm) |  | specific |
| DynamicEQ | specific | specific | 25 | specific | specific |
| Equalizer | specific | specific | 2 | specific | specific |
| Expander |  | specific | 16 |  | specific |
| Filter | specific | specific | 2 |  | specific |
| Follower |  | specific | 14 |  | specific |
| FrequencyShifter |  | specific | 26 |  | specific |
| Gain |  | specific | 0 |  | specific |
| Gate | specific | specific | 15 |  | specific |
| Granulator |  | specific | 3 |  | specific |
| Highpass | specific | specific | 10 |  | specific |
| HysteresisDistortion |  | specific | 37 | specific |  |
| Limiter |  | specific | 22 | specific | specific |
| Lofi |  | specific | 31 | specific |  |
| Looper | specific | specific | 28 | specific |  |
| MatrixDelay | specific | specific | 17 | specific | specific |
| Mixer | specific | specific | 12 |  | specific |
| ModalBank |  | specific | 39 | specific | specific |
| ModulatedDelay | specific | specific | 6 |  | specific |
| MultibandCompressor |  | specific | 24 | specific | specific |
| Multiply |  | specific | 1 |  |  |
| OctaveDivider |  | specific | 21 | specific | specific |
| OversampledCompressor |  | specific | 35 | specific |  |
| OversampledGate |  | specific | 34 | specific |  |
| PeakFollowerLimiter |  | specific | 33 | specific |  |
| Phaser | specific | specific | 9 |  | specific |
| PitchTracker |  | specific | 45 | specific | fixed |
| PlateReverb |  | specific | 38 | specific |  |
| Rectifier |  | specific | 30 | specific |  |
| ResonantDelay | specific | specific | 18 | specific | specific |
| Reverb | specific | specific | 8 |  | specific |
| SpectralBlur |  | specific | 40 | specific |  |
| SpectralDelay |  | specific | 41 | specific |  |
| SpectralDenoiser |  | specific | 44 | specific |  |
| SpectralFreeze |  | specific | 29 | specific |  |
| SpectralMorph |  | specific | 42 | specific | specific |
| SympatheticStrings |  | specific | 36 | specific |  |
| TapDelay | specific | specific | 5 | specific | specific |
| TransientShaper |  | specific | 23 | specific | specific |
| Waveshaper |  | specific | 4 |  | specific |

## Lighting catalogue

Defaults from uFor and matching lyte EFFECT_RENDERERS entries.
A renderer entry does not establish device compatibility.

| Effect | Family | Renderer | Parameters and defaults |
|---|---|---|---|
| alternates | patterns | alternates.Alternates | `color1=[255, 255, 255]`, `color2=[0, 0, 0]`, `max_led=None` |
| audio_spectrum | reactive | AudioSpectrum | `palette=[[255, 0, 51], [255, 178, 0], [0, 204, 255], [178, 0, 255]]`, `gain=1.5`, `smoothing=10` |
| aurora | fields | aurora.Aurora | `palette=[[20, 220, 120], [30, 100, 255], [180, 40, 255], [10, 255, 210]]`, `band_count=4`, `softness=0.16`, `intensity=0.8`, `speed=1.0`, `seed=None` |
| candle_bank | fields | candle_bank.CandleBank | `color=[255, 120, 30]`, `zone_size=8`, `base_level=0.55`, `flicker=0.18`, `flare_rate=0.3`, `speed=1.0`, `seed=None` |
| cellular_automaton | simulations | cellular_automaton.CellularAutomaton | `palette=[[0, 0, 0], [20, 40, 120], [40, 220, 180], [255, 240, 120]]`, `rule=110`, `initial_density=0.25`, `generation_rate=10.0`, `history_decay=1.8`, `boundary_mode='ring'`, `speed=1.0`, `seed=None` |
| colliding_particles | simulations | colliding_particles.CollidingParticles | `palette=[[255, 50, 30], [255, 220, 40], [30, 220, 180], [80, 100, 255], [220, 50, 255]]`, `particle_count=5`, `radius=1.5`, `trail_decay=4.0`, `collision_flash=0.7`, `speed=1.0`, `seed=None` |
| color_chase | events | color_chase.ColorChase | `color=[255, 0, 0]`, `width=1`, `start=0`, `end=None`, `step=1` |
| color_fade | fields | color_fade.ColorFade | `colors=[[255, 0, 0]]`, `level_step=5`, `start=0`, `end=None` |
| color_fill | patterns | color_fill.ColorFill | `color=[255, 0, 0]` |
| color_pattern | patterns | color_pattern.ColorPattern | `colors=[[255, 0, 0], [0, 255, 0], [0, 0, 255]]`, `width=1`, `reverse=False` |
| color_wipe | patterns | color_wipe.ColorWipe | `color=[255, 0, 0]`, `start=0`, `end=None`, `step=1` |
| confetti_with_decay | events | confetti_with_decay.ConfettiWithDecay | `palette=[[255, 40, 80], [255, 220, 40], [30, 220, 180], [80, 100, 255]]`, `spawn_rate=8.0`, `decay=2.5`, `width=1`, `speed=1.0`, `seed=None` |
| expanding_ripples | events | expanding_ripples.ExpandingRipples | `palette=[[40, 120, 255], [20, 255, 180], [220, 80, 255]]`, `origins=[0.5]`, `event_rate=0.35`, `propagation_speed=12.0`, `width=1.8`, `decay=0.7`, `speed=1.0`, `seed=None` |
| exponential_fade | fields | exponential_fade.ExponentialFade | `ratio=0.98`, `color=[255, 0, 0]` |
| fire_and_embers | simulations | fire_and_embers.FireAndEmbers | `palette=[[0, 0, 0], [120, 0, 0], [255, 50, 0], [255, 190, 20], [255, 255, 220]]`, `cooling=1.4`, `diffusion=4.0`, `spark_rate=12.0`, `wind=3.0`, `origin='start'`, `speed=1.0`, `seed=None` |
| fire_flies | events | fire_flies.FireFlies | `colors=[[255, 0, 0]]`, `width=1`, `count=1`, `start=0`, `end=None`, `seed=None` |
| grey_code | patterns | grey_code.GreyCode | `offsets=[0, 100, 200]`, `speeds=[-0.01, 0.023, 0.014]` |
| halves_rainbow | fields | halves_rainbow.HalvesRainbow | `max_led=None`, `center_out=True`, `rainbow_inc=4`, `step=1` |
| hamiltonian | patterns | hamiltonian.Hamiltonian | `speed=25`, `n=8`, `order='rgb'`, `inverted=''`, `pre_fill=False` |
| interference | fields | interference.Interference | `palette=[[5, 0, 20], [200, 20, 120], [30, 220, 255]]`, `wavelengths=[13.0, 23.0, 37.0]`, `rates=[1.0, -0.63, 0.37]`, `phase_offsets=[0.0, 1.7, 3.1]`, `contrast=1.4`, `speed=1.0` |
| larson_scanner | events | larson_scanner.LarsonScanner | `color=[255, 0, 0]`, `tail=2`, `start=0`, `end=None`, `step=1`, `rainbow=False` |
| lightning_storm | events | lightning_storm.LightningStorm | `color=[200, 220, 255]`, `flash_rate=0.35`, `maximum_burst=4`, `branch_width=5.0`, `afterglow=8.0`, `speed=1.0`, `seed=None` |
| linear_gradient | fields | linear_gradient.LinearGradient | `start=1`, `end=0`, `mask=[1, 1, 1]` |
| linear_rainbow | fields | linear_rainbow.LinearRainbow | `max_led=None`, `individual_pixel=False`, `step=1` |
| log_gradient | fields | log_gradient.LogGradient | `start=1`, `end=0`, `base=10`, `mask=[1, 1, 1]` |
| ocean_current | fields | ocean_current.OceanCurrent | `palette=[[0, 5, 20], [0, 50, 120], [0, 170, 210], [180, 255, 255]]`, `wave_count=3`, `crest_rate=0.8`, `turbulence=0.2`, `speed=1.0`, `seed=None` |
| packet_traffic | events | packet_traffic.PacketTraffic | `palette=[[50, 220, 255], [255, 70, 130], [255, 210, 50]]`, `direction='both'`, `packet_rate=1.2`, `minimum_length=4`, `maximum_length=12`, `error_rate=0.15`, `speed=1.0`, `seed=None` |
| palette_conveyor | fields | palette_conveyor.PaletteConveyor | `palette=[[255, 0, 80], [255, 180, 0], [0, 220, 140], [30, 80, 255]]`, `stop_spacing=8.0`, `speed=1.0`, `reverse=False`, `interpolation='smooth'` |
| party_mode | simulations | party_mode.PartyMode | `colors=[[255, 0, 0], [0, 255, 0], [0, 0, 255]]` |
| pixel_ping_pong | events | pixel_ping_pong.PixelPingPong | `color=[255, 255, 255]`, `max_led=None`, `total_pixels=1`, `fade_delay=1` |
| pulse | events | pulse.Pulse | `colors=[[255, 0, 0]]`, `tail=2`, `chance=30`, `min_speed=1`, `max_speed=5`, `seed=None` |
| rain | events | rain.Rain | `colors=[[70, 70, 70], [35, 35, 35], [80, 20, 20], [20, 80, 20]]`, `rate=10`, `seed=None` |
| rainbow | fields | rainbow.Rainbow | `start=0`, `end=None`, `step=1` |
| rainbow_cycle | fields | rainbow_cycle.RainbowCycle | `start=0`, `end=None`, `step=1` |
| random_walk | simulations | random_walk.RandomWalk | `speed=10`, `variance=1`, `bounds=[0, 180]`, `color=None`, `period=0`, `pre_fill=False`, `seed=None` |
| randomize | simulations | randomize.Randomize | `seed=None` |
| reaction_diffusion_strip | simulations | reaction_diffusion_strip.ReactionDiffusionStrip | `palette=[[5, 0, 20], [40, 20, 130], [20, 190, 190], [240, 230, 120]]`, `activator_diffusion=0.16`, `inhibitor_diffusion=0.08`, `feed_rate=0.035`, `kill_rate=0.06`, `steps_per_second=80.0`, `boundary_mode='ring'`, `speed=1.0`, `seed=None` |
| saber_blade | patterns | saber_blade.SaberBlade | `colors=[[255, 0, 0]]`, `speed=1` |
| searchlights | events | searchlights.Searchlights | `colors=[[60, 179, 113], [147, 112, 219], [199, 21, 133]]`, `tail=5`, `start=0`, `end=None`, `seed=None` |
| twinkle | events | twinkle.Twinkle | `colors=[[255, 0, 0], [0, 255, 0], [0, 0, 255]]`, `density=20`, `speed=2`, `max_bright=255`, `seed=None` |
| wave | fields | wave.Wave | `color=[255, 0, 0]`, `cycles=2`, `start=0`, `end=None`, `moving=False` |
| white_twinkle | events | white_twinkle.WhiteTwinkle | `colors=[[255, 255, 255]]`, `density=80`, `speed=2`, `max_bright=255`, `seed=None` |
