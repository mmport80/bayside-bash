import 'elm-canvas'
import { Elm } from '../src/Main.elm'
import hero from '../content/hero.json'
import aliens from '../content/aliens.json'
import stage1 from '../content/stage1.json'
import stage2 from '../content/stage2.json'
import stage3 from '../content/stage3.json'
import stage4 from '../content/stage4.json'
import ending from '../content/ending.json'
import { handle as playAudio } from './audio.js'

// The canvas is a true 192 x 400 backing store that CSS scales by a whole number with
// nearest-neighbour. elm-canvas multiplies its backing store by devicePixelRatio, so
// keep the real value for layout and hide it from the component.
const realDpr = window.devicePixelRatio || 1
Object.defineProperty(window, 'devicePixelRatio', { get: () => 1 })

// settings and the stage reached, kept on the phone only
const KEY = 'bayside-bash'
const saved = (() => {
  try {
    return JSON.parse(localStorage.getItem(KEY)) || {}
  } catch {
    return {}
  }
})()

const params = new URLSearchParams(location.search)
const off = (name) => params.get(name) === 'off'

const app = Elm.Main.init({
  node: document.getElementById('app'),
  flags: {
    content: { hero, aliens, stages: [stage1, stage2, stage3, stage4], ending },
    seed: (Math.random() * 0x7fffffff) | 0,
    width: window.innerWidth,
    height: window.innerHeight,
    dpr: realDpr,
    debugKeys: import.meta.env.DEV || params.has('debug'),
    stress: params.get('test') === 'bullets',
    aimHelp: !off('aim'),
    stepBack: !off('back'),
    shake: !off('shake'),
    music: saved.music !== false,
    sounds: saved.sounds !== false,
    savedStage: Number.isInteger(saved.stage) ? saved.stage : 0,
  },
})

app.ports.audio.subscribe(playAudio)
app.ports.save.subscribe((data) => {
  try {
    localStorage.setItem(KEY, JSON.stringify(data))
  } catch {}
})
app.ports.vibrate.subscribe((ms) => {
  if (navigator.vibrate) navigator.vibrate(ms)
})
