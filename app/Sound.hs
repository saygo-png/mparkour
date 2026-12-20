{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

{- | Low-fi sound effects, synthesised with WebAudio: no sound files. The game
tells this module what happened in the ticks it ran; nothing here touches
the sim.
-}
module Sound (
  Sound (..),
  resume,
  play,
  setGlide,
) where

import Miso.FFI.QQ (js)
import Miso.String (MisoString)

data Sound
  = -- | Hitting the ground, with the speed of the impact (m/s).
    Land Double
  | GaStart
  | CheckpointReached
  | Death
  deriving stock (Eq, Show)

{- | Defines the synth (no line comments in the JS: the quasi-quoter joins
lines). Runs on the first 'resume', which must come from a click: browsers
only allow audio after a user gesture, and miso's JS must be loaded.
-}
install :: IO ()
install =
  [js|
    if (globalThis.mparkourSound) return;
    const s = { ctx: null, master: null, glide: null };
    const env = (g, t, a, d, peak) => {
      g.gain.setValueAtTime(0, t);
      g.gain.linearRampToValueAtTime(peak, t + a);
      g.gain.exponentialRampToValueAtTime(0.0001, t + a + d);
    };
    const tone = (type, f0, f1, dur, peak, delay) => {
      const c = s.ctx, t = c.currentTime + (delay || 0);
      const o = c.createOscillator(), g = c.createGain();
      o.type = type;
      o.frequency.setValueAtTime(f0, t);
      o.frequency.exponentialRampToValueAtTime(f1, t + dur);
      env(g, t, 0.005, dur, peak);
      o.connect(g).connect(s.master);
      o.start(t); o.stop(t + dur + 0.05);
    };
    const noise = (dur, freq, peak) => {
      const c = s.ctx, t = c.currentTime;
      const n = Math.floor(c.sampleRate * dur), buf = c.createBuffer(1, n, c.sampleRate);
      const d = buf.getChannelData(0);
      /* Sample-and-hold noise: a crunchy, low-fi texture. */
      let v = 0;
      for (let i = 0; i < n; i++) { if (i % 6 === 0) v = Math.random() * 2 - 1; d[i] = v; }
      const src = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain();
      src.buffer = buf; f.type = "lowpass"; f.frequency.value = freq;
      env(g, t, 0.003, dur, peak);
      src.connect(f).connect(g).connect(s.master);
      src.start(t);
    };
    s.resume = () => {
      if (!s.ctx) {
        const C = window.AudioContext || window.webkitAudioContext;
        if (!C) return;
        s.ctx = new C();
        s.master = s.ctx.createGain();
        s.master.gain.value = 0.5;
        s.master.connect(s.ctx.destination);
      }
      if (s.ctx.state === "suspended") s.ctx.resume();
    };
    s.play = (name, x) => {
      if (!s.ctx) return;
      switch (name) {
        case "land": {
          const k = Math.min(1, x / 14);
          tone("sine", 140, 45, 0.12, 0.25 + 0.45 * k);
          noise(0.08 + 0.08 * k, 500 + 1500 * k, 0.15 + 0.35 * k);
          break;
        }
        case "ga":
          tone("square", 260, 880, 0.16, 0.12);
          tone("triangle", 520, 1760, 0.2, 0.1, 0.03);
          break;
        case "checkpoint":
          [523, 659, 784, 1047].forEach((f, i) => tone("square", f, f, 0.12, 0.1, i * 0.07));
          break;
        case "death":
          tone("sawtooth", 300, 60, 0.35, 0.12);
          break;
      }
    };
    s.setGlide = (on) => {
      if (!s.ctx) return;
      const t = s.ctx.currentTime;
      if (on && !s.glide) {
        /* A soft wobbling whistle over filtered wind. */
        const o = s.ctx.createOscillator(), lfo = s.ctx.createOscillator(), lg = s.ctx.createGain();
        o.type = "triangle"; o.frequency.value = 660;
        lfo.frequency.value = 5; lg.gain.value = 18;
        lfo.connect(lg).connect(o.frequency);
        const n = s.ctx.sampleRate, buf = s.ctx.createBuffer(1, n, n), d = buf.getChannelData(0);
        for (let i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
        const w = s.ctx.createBufferSource(), f = s.ctx.createBiquadFilter();
        w.buffer = buf; w.loop = true; f.type = "bandpass"; f.frequency.value = 900; f.Q.value = 0.8;
        const g = s.ctx.createGain();
        g.gain.setValueAtTime(0, t);
        g.gain.linearRampToValueAtTime(0.07, t + 0.15);
        o.connect(g); w.connect(f).connect(g); g.connect(s.master);
        o.start(t); lfo.start(t); w.start(t);
        s.glide = { g, nodes: [o, lfo, w] };
      } else if (!on && s.glide) {
        const { g, nodes } = s.glide;
        g.gain.cancelScheduledValues(t);
        g.gain.setValueAtTime(g.gain.value, t);
        g.gain.linearRampToValueAtTime(0, t + 0.12);
        nodes.forEach((x) => x.stop(t + 0.15));
        s.glide = null;
      }
    };
    globalThis.mparkourSound = s;
  |]

-- | Sets up and starts (or unpauses) audio. Call it from a click.
resume :: IO ()
resume = install >> [js| globalThis.mparkourSound.resume(); |]

play :: Sound -> IO ()
play = \case
  Land speed -> go "land" speed
  GaStart -> go "ga" 0
  CheckpointReached -> go "checkpoint" 0
  Death -> go "death" 0
  where
    go :: MisoString -> Double -> IO ()
    go name x = [js| if (globalThis.mparkourSound) globalThis.mparkourSound.play(${name}, ${x}); |]

-- | The Angelic Descent sound: on while gliding, off otherwise.
setGlide :: Bool -> IO ()
setGlide on = [js| if (globalThis.mparkourSound) globalThis.mparkourSound.setGlide(${on}); |]
