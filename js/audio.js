// Plays what Elm asks for over the audio port: short synthesized effects and a chiptune
// loop with one layer per gun level. It decides nothing about the game.

const LEVEL = { master: 0.5, music: 0.3, sfx: 0.5 }

let ctx = null
let buses = null
let noiseBuf = null
const pulses = {}
let level = -1
let voices = null
let clock = null
let lastShot = 0

const hz = (n) => 440 * Math.pow(2, (n - 69) / 12)
const jitter = () => 1 + (Math.random() * 0.08 - 0.04)

function pulse(duty) {
  if (!pulses[duty]) {
    const n = 48
    const re = new Float32Array(n)
    const im = new Float32Array(n)
    for (let k = 1; k < n; k++) {
      re[k] = Math.sin(2 * Math.PI * k * duty) / (k * Math.PI)
      im[k] = (1 - Math.cos(2 * Math.PI * k * duty)) / (k * Math.PI)
    }
    pulses[duty] = ctx.createPeriodicWave(re, im)
  }
  return pulses[duty]
}

function start() {
  if (ctx) return
  const AC = window.AudioContext || window.webkitAudioContext
  if (!AC) return
  ctx = new AC()
  const master = ctx.createGain()
  master.gain.value = LEVEL.master
  master.connect(ctx.destination)
  const bus = (v, out = master) => {
    const g = ctx.createGain()
    g.gain.value = v
    g.connect(out)
    return g
  }
  const music = bus(LEVEL.music)
  buses = { master, music, sfx: bus(LEVEL.sfx) }
  setMix(mix.music, mix.sfx)
  // one gain per layer, faded to match the gun level
  voices = {
    bass: bus(0, music),
    drums: bus(0, music),
    melody: bus(0, music),
    harmony: bus(0, music),
    full: bus(0, music),
    fast: bus(0, music),
  }
  noiseBuf = ctx.createBuffer(1, ctx.sampleRate, ctx.sampleRate)
  const d = noiseBuf.getChannelData(0)
  for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1
  clock = { step: 0, next: ctx.currentTime + 0.1 }
  setInterval(schedule, 25)
}

// music and effects on or off, remembered until the sound starts
let mix = { music: true, sfx: true }
function setMix(music, sfx) {
  mix = { music, sfx }
  if (!buses) return
  buses.music.gain.value = music ? LEVEL.music : 0
  buses.sfx.gain.value = sfx ? LEVEL.sfx : 0
}

function unlock() {
  start()
  if (ctx && ctx.state === 'suspended' && !document.hidden) ctx.resume()
}
;['pointerdown', 'touchend', 'keydown'].forEach((e) => window.addEventListener(e, unlock, { passive: true }))
document.addEventListener('visibilitychange', () => {
  if (!ctx) return
  if (document.hidden) ctx.suspend()
  else ctx.resume()
})

function tone({ type = 'pulse', duty = 0.5, freq, to, at, dur, vol = 0.3, out }) {
  const o = ctx.createOscillator()
  if (type === 'pulse') o.setPeriodicWave(pulse(duty))
  else o.type = type
  o.frequency.setValueAtTime(freq, at)
  if (to) o.frequency.exponentialRampToValueAtTime(to, at + dur)
  const g = ctx.createGain()
  g.gain.setValueAtTime(0, at)
  g.gain.linearRampToValueAtTime(vol, at + 0.004)
  g.gain.setValueAtTime(vol, at + dur * 0.6)
  g.gain.linearRampToValueAtTime(0, at + dur)
  o.connect(g).connect(out)
  o.start(at)
  o.stop(at + dur + 0.02)
}

function noise({ at, dur, vol = 0.3, filter = 'lowpass', freq = 2000, to, q = 0.7, out }) {
  const s = ctx.createBufferSource()
  s.buffer = noiseBuf
  const f = ctx.createBiquadFilter()
  f.type = filter
  f.frequency.setValueAtTime(freq, at)
  if (to) f.frequency.exponentialRampToValueAtTime(to, at + dur)
  f.Q.value = q
  const g = ctx.createGain()
  g.gain.setValueAtTime(vol, at)
  g.gain.exponentialRampToValueAtTime(0.001, at + dur)
  s.connect(f).connect(g).connect(out)
  s.start(at, Math.random() * 0.5)
  s.stop(at + dur + 0.02)
}

// ---- music: four bars of sixteenths, one layer per hit. A tune for each stage,
// from late afternoon to night, and one for the bosses.

const SONGS = [
  {
    bpm: 132,
    roots: [45, 41, 48, 43],
    chords: [[57, 60, 64], [53, 57, 60], [55, 60, 64], [55, 59, 62]],
    tune: [76, 0, 76, 74, 72, 0, 69, 0, 72, 74, 76, 0, 74, 72, 74, 0, 72, 0, 72, 71, 69, 0, 67, 0, 69, 71, 72, 0, 71, 69, 67, 0],
  },
  {
    bpm: 136,
    roots: [38, 45, 47, 43],
    chords: [[62, 66, 69], [61, 64, 69], [59, 62, 66], [59, 62, 67]],
    tune: [74, 0, 73, 74, 76, 0, 74, 73, 71, 0, 69, 71, 73, 0, 0, 0, 74, 0, 76, 78, 79, 0, 78, 76, 74, 73, 71, 73, 74, 0, 0, 0],
  },
  {
    bpm: 140,
    roots: [40, 36, 38, 35],
    chords: [[64, 67, 71], [60, 64, 67], [62, 66, 69], [63, 66, 71]],
    tune: [76, 0, 79, 0, 78, 76, 74, 0, 72, 0, 76, 0, 74, 72, 71, 0, 74, 0, 78, 0, 76, 74, 72, 0, 71, 0, 75, 0, 78, 0, 0, 0],
  },
  {
    bpm: 144,
    roots: [36, 44, 39, 46],
    chords: [[60, 63, 67], [56, 60, 63], [58, 63, 67], [58, 62, 65]],
    tune: [72, 0, 75, 0, 79, 0, 77, 75, 72, 0, 75, 77, 79, 0, 0, 0, 80, 0, 79, 77, 75, 0, 74, 75, 74, 0, 70, 0, 72, 0, 0, 0],
  },
  {
    bpm: 156,
    roots: [45, 45, 41, 43],
    chords: [[57, 60, 64], [57, 60, 64], [53, 57, 60], [55, 59, 62]],
    tune: [69, 0, 72, 69, 76, 0, 74, 72, 69, 0, 72, 69, 77, 76, 74, 0, 69, 0, 72, 69, 76, 0, 79, 77, 76, 74, 72, 71, 69, 0, 0, 0],
  },
]
let song = SONGS[0]

function setSong(n) {
  const next = SONGS[n] || SONGS[0]
  if (next === song) return
  song = next
  if (clock) clock.step = 0
}

function schedule() {
  if (!ctx || ctx.state !== 'running') return
  while (clock.next < ctx.currentTime + 0.12) {
    playStep(clock.step, clock.next)
    clock.step = (clock.step + 1) % 64
    clock.next += 60 / song.bpm / 4
  }
}

function playStep(i, at) {
  const bar = Math.floor(i / 16)
  const s = i % 16
  const STEP = 60 / song.bpm / 4
  const root = song.roots[bar]
  const chord = song.chords[bar]
  if (s % 2 === 0) tone({ type: 'triangle', freq: hz(root + (s % 4 === 2 ? 12 : 0)), at, dur: STEP * 1.8, vol: 0.5, out: voices.bass })
  if (s % 4 === 0) tone({ type: 'sine', freq: 150, to: 45, at, dur: 0.12, vol: 0.6, out: voices.drums })
  if (s % 2 === 1) noise({ at, dur: 0.03, vol: 0.15, filter: 'highpass', freq: 7000, out: voices.drums })
  if (s % 2 === 0) {
    const n = song.tune[(i / 2) % 32]
    if (n) tone({ duty: 0.25, freq: hz(n), at, dur: STEP * 1.7, vol: 0.22, out: voices.melody })
  }
  if (s % 4 === 0) chord.forEach((n) => tone({ duty: 0.5, freq: hz(n), at, dur: STEP * 3.5, vol: 0.06, out: voices.harmony }))
  if (s === 4 || s === 12) noise({ at, dur: 0.12, vol: 0.35, filter: 'bandpass', freq: 1800, q: 0.6, out: voices.full })
  if (s === 10 || s === 14) tone({ type: 'sine', freq: 150, to: 45, at, dur: 0.1, vol: 0.5, out: voices.full })
  tone({ duty: 0.125, freq: hz(chord[s % 3] + 12 + (s % 6 >= 3 ? 12 : 0)), at, dur: STEP * 0.8, vol: 0.07, out: voices.fast })
}

function setLevel(n) {
  level = n
  if (!ctx) return
  const want = {
    bass: n >= 0,
    drums: n >= 0,
    melody: n >= 1,
    harmony: n >= 2,
    full: n >= 3,
    fast: n >= 4,
  }
  const t = ctx.currentTime
  for (const [k, g] of Object.entries(voices)) {
    g.gain.cancelScheduledValues(t)
    g.gain.setValueAtTime(g.gain.value, t)
    g.gain.linearRampToValueAtTime(want[k] ? 1 : 0, t + (want[k] ? 0.05 : 0.4))
  }
}

// ---- effects

function sfx(name, lvl) {
  const at = ctx.currentTime + 0.005
  const out = buses.sfx
  switch (name) {
    case 'shot': {
      if (at - lastShot < 0.05) return
      lastShot = at
      tone({ duty: 0.25, freq: (520 + lvl * 90) * jitter(), to: 300 + lvl * 60, at, dur: 0.03, vol: 0.05 + lvl * 0.008, out })
      break
    }
    case 'hit':
      noise({ at, dur: 0.18, vol: 0.5, freq: 3000, to: 300, out })
      tone({ freq: 900, to: 160, at, dur: 0.22, vol: 0.25, out })
      // the rising chime says the gun got better
      for (let k = 0; k <= lvl; k++) tone({ duty: 0.25, freq: hz(72 + k * 4), at: at + 0.3 + k * 0.05, dur: 0.08, vol: 0.18, out })
      break
    case 'drink':
      ;[0, 0.07, 0.14].forEach((d, k) => tone({ type: 'sine', freq: 300 + k * 160, to: 700 + k * 200, at: at + d, dur: 0.08, vol: 0.3, out }))
      noise({ at, dur: 0.3, vol: 0.12, filter: 'bandpass', freq: 1200, out })
      break
    case 'pop':
      noise({ at, dur: 0.08, vol: 0.3, filter: 'bandpass', freq: 1400, out })
      tone({ duty: 0.5, freq: 420, to: 880, at, dur: 0.07, vol: 0.12, out })
      break
    case 'bigpop':
      noise({ at, dur: 0.35, vol: 0.45, freq: 2500, to: 200, out })
      tone({ duty: 0.5, freq: 300, to: 1200, at, dur: 0.2, vol: 0.15, out })
      break
    case 'tick':
      noise({ at, dur: 0.02, vol: 0.06, filter: 'highpass', freq: 3000, out })
      break
    case 'clink':
      tone({ type: 'triangle', freq: 1800 * jitter(), at, dur: 0.04, vol: 0.06, out })
      break
    case 'enemy':
      tone({ duty: 0.5, freq: 260, to: 200, at, dur: 0.06, vol: 0.06, out })
      break
    case 'drop':
      tone({ type: 'sine', freq: 1000, to: 600, at, dur: 0.12, vol: 0.2, out })
      break
    case 'beam':
      tone({ type: 'sine', freq: 1400, to: 300, at, dur: 0.25, vol: 0.06, out })
      break
    case 'knockout':
      ;[67, 63, 60, 55].forEach((n, k) => tone({ duty: 0.5, freq: hz(n), at: at + k * 0.12, dur: 0.11, vol: 0.2, out }))
      break
    case 'horn':
      ;[0, 0.35].forEach((d) => {
        tone({ duty: 0.5, freq: hz(64), at: at + d, dur: 0.28, vol: 0.14, out })
        tone({ duty: 0.5, freq: hz(68), at: at + d, dur: 0.28, vol: 0.1, out })
      })
      break
    case 'stunned':
      noise({ at, dur: 0.6, vol: 0.5, freq: 2500, to: 150, out })
      for (let k = 0; k < 16; k++) noise({ at: at + 0.4 + k * 0.06, dur: 0.05, vol: 0.25, filter: 'bandpass', freq: 1600, out })
      break
    case 'surprise':
      tone({ duty: 0.25, freq: 300, to: 1200, at, dur: 0.12, vol: 0.18, out })
      tone({ duty: 0.5, freq: 1200, to: 900, at: at + 0.12, dur: 0.1, vol: 0.12, out })
      break
    case 'whistle':
      ;[0, 0.18].forEach((d) => {
        tone({ type: 'sine', freq: 2100, to: 2300, at: at + d, dur: 0.14, vol: 0.12, out })
        tone({ type: 'sine', freq: 2600, at: at + d, dur: 0.14, vol: 0.06, out })
      })
      break
    case 'save':
      ;[60, 64, 67, 72].forEach((n, k) => tone({ type: 'triangle', freq: hz(n), at: at + k * 0.07, dur: 0.16, vol: 0.2, out }))
      break
    case 'ufo':
      for (let k = 0; k < 6; k++) tone({ type: 'sine', freq: 90, to: 120, at: at + k * 0.5, dur: 0.5, vol: 0.12, out })
      break
    case 'door':
      tone({ type: 'triangle', freq: 220, to: 330, at, dur: 0.35, vol: 0.08, out })
      noise({ at: at + 0.3, dur: 0.08, vol: 0.2, freq: 600, out })
      break
    case 'shout':
      noise({ at, dur: 0.5, vol: 0.25, filter: 'bandpass', freq: 900, q: 1.5, out })
      ;[57, 60, 64].forEach((n) => tone({ duty: 0.5, freq: hz(n), to: hz(n + 5), at, dur: 0.5, vol: 0.12, out }))
      break
    case 'leave':
      tone({ type: 'sine', freq: 200, to: 1600, at, dur: 1.6, vol: 0.15, out })
      for (let k = 0; k < 12; k++) tone({ duty: 0.25, freq: hz(76 + (k % 4) * 3), at: at + k * 0.12, dur: 0.06, vol: 0.06, out })
      break
    case 'blow':
      noise({ at, dur: 0.5, vol: 0.3, filter: 'bandpass', freq: 1800, to: 600, out })
      break
    case 'birthday': {
      // the traditional tune, three in a bar
      const b = 0.42
      const tune = [
        [67, 0.75], [67, 0.25], [69, 1], [67, 1], [72, 1], [71, 2],
        [67, 0.75], [67, 0.25], [69, 1], [67, 1], [74, 1], [72, 2],
        [67, 0.75], [67, 0.25], [79, 1], [76, 1], [72, 1], [71, 1], [69, 2],
        [77, 0.75], [77, 0.25], [76, 1], [72, 1], [74, 1], [72, 3],
      ]
      let t = at + 0.3
      for (const [n, d] of tune) {
        tone({ duty: 0.25, freq: hz(n), at: t, dur: d * b * 0.9, vol: 0.16, out })
        tone({ type: 'triangle', freq: hz(n - 12), at: t, dur: d * b * 0.9, vol: 0.1, out })
        t += d * b
      }
      break
    }
    case 'rescue':
    case 'clear':
      ;[60, 64, 67, 72, 76, 79, 84].forEach((n, k) => tone({ duty: 0.25, freq: hz(n), at: at + k * 0.07, dur: 0.1, vol: 0.18, out }))
      break
  }
}

export function handle(cues) {
  for (const c of cues) {
    if (c.kind === 'start') unlock()
    else if (c.kind === 'music') setLevel(c.level)
    else if (c.kind === 'song') setSong(c.n)
    else if (c.kind === 'mix') setMix(c.music, c.sfx)
    else if (c.kind === 'sfx' && ctx && ctx.state === 'running') sfx(c.name, c.level)
  }
  if (ctx && voices && cues.some((c) => c.kind === 'start')) setLevel(level)
}
