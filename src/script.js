import { Elm } from './Main.elm'

// <dither-img src="..."> draws an image reduced to 8-bit colour
// (3 bits red, 3 bits green, 2 bits blue = 256 colours) with ordered dithering.
const BAYER = [
  [0, 8, 2, 10],
  [12, 4, 14, 6],
  [3, 11, 1, 9],
  [15, 7, 13, 5]
]

function quantize(value, levels, threshold) {
  const step = 255 / (levels - 1)
  const level = Math.round(value / step + threshold)
  return Math.max(0, Math.min(levels - 1, level)) * step
}

class DitherImg extends HTMLElement {
  static get observedAttributes() {
    return ['src']
  }

  connectedCallback() {
    if (!this.canvas) {
      this.canvas = document.createElement('canvas')
      this.appendChild(this.canvas)
    }
    this.draw()
  }

  attributeChangedCallback() {
    if (this.canvas) this.draw()
  }

  draw() {
    const src = this.getAttribute('src')
    if (!src) return
    const img = new Image()
    img.crossOrigin = 'anonymous'
    img.onload = () => {
      if (this.getAttribute('src') !== src) return
      const { naturalWidth: w, naturalHeight: h } = img
      const canvas = this.canvas
      canvas.width = w
      canvas.height = h
      const ctx = canvas.getContext('2d')
      ctx.drawImage(img, 0, 0)
      const data = ctx.getImageData(0, 0, w, h)
      const px = data.data
      for (let y = 0; y < h; y++) {
        for (let x = 0; x < w; x++) {
          const i = (y * w + x) * 4
          const t = (BAYER[y % 4][x % 4] + 0.5) / 16 - 0.5
          px[i] = quantize(px[i], 8, t)
          px[i + 1] = quantize(px[i + 1], 8, t)
          px[i + 2] = quantize(px[i + 2], 4, t)
        }
      }
      ctx.putImageData(data, 0, 0)
    }
    img.src = src
  }
}

customElements.define('dither-img', DitherImg)

const app = Elm.Main.init({
  node: document.querySelector('main'),
  flags: {
    cores: navigator.hardwareConcurrency || 1,
    // navigator.deviceMemory is in GB (Chromium only); 0 means unknown
    memoryMb: Math.round((navigator.deviceMemory || 0) * 1024),
    year: new Date().getFullYear()
  }
})

// Typing anywhere on the page goes to the command prompt.
document.addEventListener('keydown', (event) => {
  const prompt = document.getElementById('prompt')
  if (!prompt || document.activeElement === prompt) return
  if (event.ctrlKey || event.metaKey || event.altKey) return
  if (event.key.length === 1 || event.key === 'Backspace') {
    prompt.focus()
  }
})
