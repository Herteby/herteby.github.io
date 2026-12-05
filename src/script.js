import { Elm } from './Main.elm'

const app = Elm.Main.init({
  node: document.querySelector('main'),
  flags: {
    cores: navigator.hardwareConcurrency || 1,
    // navigator.deviceMemory is in GB (Chromium only); 0 means unknown
    memoryMb: Math.round((navigator.deviceMemory || 0) * 1024),
    year: new Date().getFullYear()
  }
})
