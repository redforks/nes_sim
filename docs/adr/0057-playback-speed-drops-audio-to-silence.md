# Playback Speed Drops Audio to Silence at Non-1x Speeds

## Status

accepted

## Context

**Playback Speed** (Player 1 hold for 4x or 1/4x) scales how many emulated
frames run per nominal frame interval. The APU still produces one frame's
worth of samples per emulated frame at the machine's sample rate
(ADR 0054), and the live audio sink consumes samples at that fixed rate.
At 1x the two rates agree. At 4x four frames' samples arrive per interval
and at 1/4x one frame's samples arrive per four intervals, so the audio
path needs a policy for non-1x speeds — and any policy that keeps the
samples must decide what to do with their pitch.

## Decision

- **Drop stepped samples to silence while the multiplier is not 1x.** The
  frames still step, still capture for the Rewind Buffer and still feed
  the APU Monitor from the raw samples; only the live sink is spared the
  samples. Once per stepped batch the sink instead receives one stretch
  of silence sized to the nominal interval that batch covered — one
  nominal frame's worth for four stepped frames at 4x, four frames'
  worth for one stepped frame at 1/4x, with the fractional remainder
  carried across batches — so the sink is fed for exactly the wall-clock
  interval being emulated, neither faster nor slower, and no backlog of
  silence can build up to play after the modifier is released. Engaging
  a non-1x speed also discards audio queued at 1x before the first
  modified batch. No pitch processing of any kind is introduced. At 1x
  the audio path is unchanged, bit-for-bit.
- **The speed itself stays legible:** the status line shows `| 4x` or
  `| 1/4x` while the *effective* multiplier is not 1x (holding both
  bindings cancels to 1x and shows nothing), so silence paired with a
  fast picture reads as "skipping", not as an audio fault.

## Considered Options

- **Resample the samples to the sink rate (pitch up at 4x, pitch down at
  1/4x).** Rejected: it needs a resampler plus buffer bookkeeping in the
  host path, and the result is misleading — chip audio at four times the
  pitch is garbled, and 1/4x pitch-down smears what little signal survives.
  Players holding a skip modifier gain no information from it.
- **Pitch-preserved time-stretching.** Rejected for the same cost with
  worse artefacts: time-stretching chip waveforms adds latency and
  phasiness, needs look-ahead buffering the momentary modifier cannot
  hide, and is far more machinery than a hold-to-skip control warrants.
- **Feed the samples unchanged and let the sink absorb the rate
  difference.** Rejected: at 4x the queue grows without bound for as long
  as the modifier is held (and the backlog then plays back late), and at
  1/4x the sink starves between frames. Either way audio and picture
  drift apart.

## Consequences

- There is no audio at 4x or 1/4x: sound effects and music cues that
  could otherwise signal game events are absent while a speed modifier
  is held. This is accepted because the modifier is momentary and
  deliberate, the status line announces the speed, and release restores
  1x audio immediately — but it is a real trade-off, not a free one. A
  future pitch option would revisit this ADR rather than quietly change
  the non-1x path.
- The APU Monitor still shows the raw channel activity at non-1x
  speeds; only what the player hears is silenced.
- Rewind Buffer recording is per emulated frame at every speed, so
  rewinding out of a fast-forwarded stretch still lands on the same
  entries as if the stretch had run at 1x.
