// ============================================================
//  PSYCHEDELIC AUDIO VISUALIZER  —  upgraded visual engine
// ============================================================

"use strict";

// ── canvas resolution ──────────────────────────────────────
let SCREEN_W = 1280;
let SCREEN_H = 720;

// offscreen grid we render every pixel into
const GRID_W = 320;
const GRID_H = 200;

// ── audio analyser constants ───────────────────────────────
const FFT_SIZE        = 2048;
const AUDIO_SMOOTHING = 0.82;          // slightly faster than before
const PULSE_SMOOTH    = 0.62;

// ── palette definitions ────────────────────────────────────
const PALETTES = [
  { name:"Psychedelic Bloom", hueOffset:0.00, hueShiftScale:2.2, satPower:1.7, valBoost:0.28 },
  { name:"Xbox Classic",      hueOffset:0.60, hueShiftScale:1.0, satPower:1.0, valBoost:0.00 },
  { name:"Deep Ocean",        hueOffset:0.55, hueShiftScale:0.9, satPower:1.3, valBoost:-0.05 },
  { name:"Neon Arcade",       hueOffset:0.80, hueShiftScale:1.6, satPower:1.8, valBoost:0.22 },
  { name:"Hyper Sunset",      hueOffset:0.05, hueShiftScale:2.0, satPower:2.1, valBoost:0.30 },
  { name:"Cryo Aurora",       hueOffset:0.45, hueShiftScale:1.5, satPower:1.7, valBoost:0.18 },
  { name:"Acid Chrome",       hueOffset:0.15, hueShiftScale:2.5, satPower:2.3, valBoost:0.35 },
  { name:"Plasma Void",       hueOffset:0.70, hueShiftScale:1.8, satPower:2.0, valBoost:0.20 },
];

const PALETTE_FADE_TIME          = 4.0;
const AUTO_PALETTE_MIN_INTERVAL  = 16.0;
const AUTO_PALETTE_ENERGY_THRESH = 2.8;

let currentPaletteIndex  = 0;
let previousPaletteIndex = 0;
let paletteBlend         = 1.0;
let autoPaletteTimer     = 0.0;
let currentPalette       = PALETTES[0];

// ── kaleidoscope config ────────────────────────────────────
const KALEIDO_BASE = 8;
const KALEIDO_MIN  = 6;
const KALEIDO_MAX  = 28;

// ── canvas setup ───────────────────────────────────────────
const mainCanvas = document.getElementById("mainCanvas");
const mainCtx    = mainCanvas.getContext("2d");

// offscreen low-res pixel buffer
const gridCanvas    = document.createElement("canvas");
gridCanvas.width    = GRID_W;
gridCanvas.height   = GRID_H;
const gridCtx       = gridCanvas.getContext("2d");
const gridImageData = gridCtx.createImageData(GRID_W, GRID_H);
const gridPixels    = gridImageData.data;

// second canvas for bloom compositing
const bloomCanvas   = document.createElement("canvas");
const bloomCtx      = bloomCanvas.getContext("2d");

function resizeCanvas() {
  const dpr = window.devicePixelRatio || 1;
  const w   = window.innerWidth  || SCREEN_W;
  const h   = window.innerHeight || SCREEN_H;

  mainCanvas.style.width  = w + "px";
  mainCanvas.style.height = h + "px";
  mainCanvas.width        = w * dpr;
  mainCanvas.height       = h * dpr;
  mainCtx.setTransform(dpr, 0, 0, dpr, 0, 0);

  bloomCanvas.width  = w;
  bloomCanvas.height = h;

  SCREEN_W = w;
  SCREEN_H = h;
}

resizeCanvas();
window.addEventListener("resize", resizeCanvas);

// ── precomputed polar grid ─────────────────────────────────
const GX    = new Float32Array(GRID_W * GRID_H);
const GY    = new Float32Array(GRID_W * GRID_H);
const GR    = new Float32Array(GRID_W * GRID_H);
const GTheta    = new Float32Array(GRID_W * GRID_H);
const GThetaSin = new Float32Array(GRID_W * GRID_H);
const GThetaCos = new Float32Array(GRID_W * GRID_H);

(function initGrid() {
  const xMin = -1.6, xMax = 1.6;
  const yMin = -1.0, yMax = 1.0;
  for (let j = 0; j < GRID_H; j++) {
    const yv = yMin + (yMax - yMin) * (j / (GRID_H - 1));
    for (let i = 0; i < GRID_W; i++) {
      const xv  = xMin + (xMax - xMin) * (i / (GRID_W - 1));
      const idx = j * GRID_W + i;
      GX[idx]       = xv;
      GY[idx]       = yv;
      const r       = Math.sqrt(xv * xv + yv * yv);
      const th      = Math.atan2(yv, xv);
      GR[idx]       = r;
      GTheta[idx]   = th;
      GThetaSin[idx] = Math.sin(th);
      GThetaCos[idx] = Math.cos(th);
    }
  }
})();

// ── audio state ────────────────────────────────────────────
let audioCtx = null, analyser = null;
let timeDomainData = null, freqData = null;
let sampleRate = 44100;

let freqs        = null;
let subBassMask  = null, bassMask  = null;
let midBassMask  = null, midMask   = null;
let trebleMask   = null, airMask   = null;

let audioVolume    = 0, subBassEnergy = 0, bassEnergy   = 0;
let midBassEnergy  = 0, midEnergy     = 0, trebleEnergy = 0;
let airEnergy      = 0, spectralCentroid = 0;

let bassPulse       = 0, prevBassPulse    = 0;
let subBassPulse    = 0, prevSubBassPulse = 0;
let lastBlockTime   = performance.now();

// transient / onset tracking
let lastSubBassOnsetScaled = 0;
let lastBassOnsetScaled    = 0;

// beat model
let beatEnergy    = 0, prevBeatEnergy = 0;
let beatTrigger   = 0, beatPhase      = 0;
let beatTempo     = 2.0, beatInterval = 0.5;
let lastBeatTime  = performance.now();

// ── visual phases ──────────────────────────────────────────
let phaseRadial  = 0, phaseAngular = 0, phaseRipple = 0;
let phaseHue     = 0, phasePulse   = 0, phaseWarp   = 0;
let phaseTunnel  = 0, phaseSpiral  = 0, phaseChrome = 0;

// ── shockwave pool ─────────────────────────────────────────
const MAX_SHOCKWAVES = 12;
const shockwaves = [];
for (let i = 0; i < MAX_SHOCKWAVES; i++) {
  shockwaves.push({ active:false, r:0, speed:0, alpha:0, hue:0, width:0 });
}

function spawnShockwave(strength, hue) {
  for (let i = 0; i < MAX_SHOCKWAVES; i++) {
    const sw = shockwaves[i];
    if (!sw.active) {
      sw.active = true;
      sw.r      = 0.02;
      sw.speed  = 0.55 + strength * 0.55;
      sw.alpha  = Math.min(0.85 + strength * 0.15, 1.0);
      sw.hue    = hue;
      sw.width  = 0.012 + strength * 0.018;
      return;
    }
  }
  // no slot free — overwrite oldest (index 0 in circular sense)
  const sw   = shockwaves[0];
  sw.active  = true; sw.r = 0.02;
  sw.speed   = 0.55 + strength * 0.55;
  sw.alpha   = Math.min(0.85 + strength * 0.15, 1.0);
  sw.hue     = hue; sw.width = 0.012 + strength * 0.018;
}

// ── rolling history helpers ────────────────────────────────
const volumeHistory = new Float32Array(8);
const bassHistory   = new Float32Array(8);
let historyIndex    = 0;

const dtHistory = new Float32Array(8);
dtHistory.fill(1 / 60);
let dtIndex = 0;

// ── util ───────────────────────────────────────────────────
function lerp(a, b, t) { return a + (b - a) * t; }

function hsvToRgb(h, s, v) {
  const i   = Math.floor(h * 6);
  const f   = h * 6 - i;
  const p   = v * (1 - s);
  const q   = v * (1 - f * s);
  const t   = v * (1 - (1 - f) * s);
  const m   = ((i % 6) + 6) % 6;
  let r, g, b;
  switch (m) {
    case 0: r=v; g=t; b=p; break;
    case 1: r=q; g=v; b=p; break;
    case 2: r=p; g=v; b=t; break;
    case 3: r=p; g=q; b=v; break;
    case 4: r=t; g=p; b=v; break;
    case 5: r=v; g=p; b=q; break;
  }
  return [r, g, b];
}

// ── palette blending ───────────────────────────────────────
function getActivePalette() {
  const a = PALETTES[previousPaletteIndex];
  const b = PALETTES[currentPaletteIndex];
  const t = paletteBlend;
  return {
    hueOffset:     lerp(a.hueOffset,     b.hueOffset,     t),
    hueShiftScale: lerp(a.hueShiftScale, b.hueShiftScale, t),
    satPower:      lerp(a.satPower,      b.satPower,      t),
    valBoost:      lerp(a.valBoost,      b.valBoost,      t),
  };
}

function startPaletteTransition(newIndex) {
  if (newIndex === currentPaletteIndex) return;
  previousPaletteIndex = currentPaletteIndex;
  currentPaletteIndex  = newIndex;
  currentPalette       = PALETTES[newIndex];
  paletteBlend         = 0.0;
}

// ── FFT band mask builder ──────────────────────────────────
function initFftHelpers() {
  const bins = analyser.frequencyBinCount;
  sampleRate = audioCtx.sampleRate;
  freqs = new Float32Array(bins);
  for (let i = 0; i < bins; i++) freqs[i] = i * sampleRate / (2 * bins);

  function mask(lo, hi) {
    const m = new Uint8Array(bins);
    for (let i = 0; i < bins; i++) if (freqs[i] >= lo && freqs[i] < hi) m[i] = 1;
    return m;
  }
  subBassMask = mask(20,   60);
  bassMask    = mask(60,  120);
  midBassMask = mask(120, 250);
  midMask     = mask(250, 2000);
  trebleMask  = mask(2000,10000);
  airMask     = mask(10000,20000);
}

// ── audio init ─────────────────────────────────────────────
async function initAudio(deviceId) {
  audioCtx = new (window.AudioContext || window.webkitAudioContext)();
  analyser = audioCtx.createAnalyser();
  analyser.fftSize               = FFT_SIZE;
  analyser.smoothingTimeConstant = AUDIO_SMOOTHING;

  const stream = await navigator.mediaDevices.getUserMedia({
    audio: {
      deviceId:          deviceId ? { exact: deviceId } : undefined,
      echoCancellation:  false,
      noiseSuppression:  false,
      autoGainControl:   false,
    }
  });
  const src = audioCtx.createMediaStreamSource(stream);
  src.connect(analyser);

  timeDomainData = new Float32Array(analyser.fftSize);
  freqData       = new Uint8Array(analyser.frequencyBinCount);
  initFftHelpers();
}

// ── audio feature extraction ───────────────────────────────
function updateAudioFeatures() {
  if (!analyser) return;

  analyser.getFloatTimeDomainData(timeDomainData);
  analyser.getByteFrequencyData(freqData);

  // RMS volume
  let sumSq = 0;
  for (let i = 0; i < timeDomainData.length; i++) {
    const v = timeDomainData[i]; sumSq += v * v;
  }
  const volInstant = Math.sqrt(sumSq / timeDomainData.length) + 1e-8;

  const bins = freqData.length;
  function bandEnergy(mask) {
    let s = 0, c = 0;
    for (let i = 0; i < bins; i++) if (mask[i]) { s += freqData[i]; c++; }
    return c > 0 ? s / c : 0;
  }

  const subBassVal  = bandEnergy(subBassMask);
  const bassVal     = bandEnergy(bassMask);
  const midBassVal  = bandEnergy(midBassMask);
  const midVal      = bandEnergy(midMask);
  const trebVal     = bandEnergy(trebleMask);
  const airVal      = bandEnergy(airMask);

  let magSum = 0, weightedSum = 0;
  for (let i = 0; i < bins; i++) { magSum += freqData[i]; weightedSum += freqs[i] * freqData[i]; }
  const centroid = magSum > 0 ? weightedSum / magSum : 0;

  const s = AUDIO_SMOOTHING;
  audioVolume      = s * audioVolume      + (1 - s) * volInstant;
  subBassEnergy    = s * subBassEnergy    + (1 - s) * subBassVal;
  bassEnergy       = s * bassEnergy       + (1 - s) * bassVal;
  midBassEnergy    = s * midBassEnergy    + (1 - s) * midBassVal;
  midEnergy        = s * midEnergy        + (1 - s) * midVal;
  trebleEnergy     = s * trebleEnergy     + (1 - s) * trebVal;
  airEnergy        = s * airEnergy        + (1 - s) * airVal;
  spectralCentroid = s * spectralCentroid + (1 - s) * centroid;

  // pulse trackers (faster smoothing for onset detection)
  prevBassPulse    = bassPulse;
  prevSubBassPulse = subBassPulse;
  bassPulse    = PULSE_SMOOTH * bassPulse    + (1 - PULSE_SMOOTH) * (bassVal + midBassVal * 0.5);
  subBassPulse = PULSE_SMOOTH * subBassPulse + (1 - PULSE_SMOOTH) * subBassVal;

  lastBlockTime = performance.now();

  const subOnset = Math.max(0, subBassPulse - prevSubBassPulse);
  const bassOnset = Math.max(0, bassPulse   - prevBassPulse);
  lastSubBassOnsetScaled = Math.min(subOnset  * 0.55, 9);
  lastBassOnsetScaled    = Math.min(bassOnset * 0.45, 7);

  // beat detection
  const rawBeat    = lastSubBassOnsetScaled * 1.2 + lastBassOnsetScaled;
  const energyRise = rawBeat - prevBeatEnergy;
  const now        = performance.now();
  const isBeat     = rawBeat > 0.9 && energyRise > 0.18;

  if (isBeat) {
    const ivl = (now - lastBeatTime) / 1000;
    if (ivl > 0.18 && ivl < 1.5) {
      beatInterval = 0.78 * beatInterval + 0.22 * ivl;
      beatTempo    = 1 / beatInterval;
    }
    lastBeatTime = now;

    // spawn a shockwave on each beat
    const hueNow = (phaseHue * 0.03 + (getActivePalette()).hueOffset) % 1;
    spawnShockwave(Math.min(rawBeat / 6, 1.0), hueNow);

    beatTrigger = Math.min(1.0, beatTrigger + 0.9);
  }

  beatTrigger  *= 0.90;
  prevBeatEnergy = rawBeat;
  beatEnergy     = rawBeat;
}

// ── main render ────────────────────────────────────────────
function renderFrame(dt) {

  // ── rolling averages ──────────────────────────────────
  volumeHistory[historyIndex] = audioVolume;
  bassHistory[historyIndex]   = subBassEnergy;
  historyIndex = (historyIndex + 1) % volumeHistory.length;

  let smoothVol = 0, smoothSub = 0;
  for (let i = 0; i < volumeHistory.length; i++) {
    smoothVol += volumeHistory[i]; smoothSub += bassHistory[i];
  }
  smoothVol /= volumeHistory.length;
  smoothSub /= bassHistory.length;

  // ── normalised feature set ─────────────────────────────
  const vol     = Math.min(smoothVol   * 140, 6.0);
  const subBass = Math.min(smoothSub   * 0.92, 10.0);
  const bass    = Math.min(bassEnergy  * 0.72, 9.0);
  const midBass = Math.min(midBassEnergy * 0.48, 8.0);
  const mids    = Math.min(midEnergy   * 0.42, 8.0);
  const treb    = Math.min(trebleEnergy * 0.37, 8.0);
  const air     = Math.min(airEnergy   * 0.30, 6.0);

  const centNorm = Math.min(Math.max((spectralCentroid - 200) / (9000 - 200), 0), 1);
  const drumCont = Math.min(bass + midBass * 0.8, 10);

  // ── tempo / beat phase ──────────────────────────────────
  const tempo = Math.max(0.7, Math.min(beatTempo || 2.0, 4.5));
  beatPhase += tempo * dt;
  if (beatPhase > 1) beatPhase -= Math.floor(beatPhase);
  const beatWave        = 0.5 + 0.5 * Math.sin(beatPhase * Math.PI * 2);
  const beatVisualPulse = beatWave * (0.35 + 0.65 * beatTrigger);

  // ── auto palette ────────────────────────────────────────
  autoPaletteTimer += dt;
  if (autoPaletteTimer > AUTO_PALETTE_MIN_INTERVAL &&
      (vol + mids + treb) > AUTO_PALETTE_ENERGY_THRESH) {
    startPaletteTransition((currentPaletteIndex + 1) % PALETTES.length);
    autoPaletteTimer = 0;
  }
  // fast flash palette on a very strong beat
  if (beatTrigger > 0.88 && Math.random() < 0.04) {
    startPaletteTransition(Math.floor(Math.random() * PALETTES.length));
    autoPaletteTimer = 0;
  }
  if (paletteBlend < 1) paletteBlend = Math.min(1, paletteBlend + dt / PALETTE_FADE_TIME);

  const AP = getActivePalette();

  // ── advance phases ───────────────────────────────────────
  const radialSpeed  = 0.28 + vol * 0.30;
  const angularSpeed = 0.20 + mids * 0.18;
  const rippleSpeed  = 0.40 + treb * 0.28;
  const hueSpeed     = 0.20 + centNorm * 0.35 + vol * 0.20;
  const warpSpeed    = 0.28 + drumCont * 0.035;
  const tunnelSpeed  = 0.35 + subBass * 0.12 + beatTrigger * 0.40;
  const spiralSpeed  = 0.15 + mids * 0.06 + treb * 0.04;
  const chromeSpeed  = 0.50 + air * 0.15 + treb * 0.10;

  phasePulse   += (0.60 + subBass * 1.0 + beatTrigger * 0.9) * dt;
  phaseRadial  += radialSpeed  * dt;
  phaseAngular += angularSpeed * dt;
  phaseRipple  += rippleSpeed  * dt;
  phaseHue     += hueSpeed     * dt;
  phaseWarp    += warpSpeed    * dt;
  phaseTunnel  += tunnelSpeed  * dt;
  phaseSpiral  += spiralSpeed  * dt;
  phaseChrome  += chromeSpeed  * dt;

  const hueCenter = (phaseHue * 0.032) % 1.0;

  // ── shockwave update ────────────────────────────────────
  for (let i = 0; i < MAX_SHOCKWAVES; i++) {
    const sw = shockwaves[i];
    if (!sw.active) continue;
    sw.r     += sw.speed * dt;
    sw.alpha -= dt * 1.2;
    if (sw.r > 2.5 || sw.alpha <= 0) sw.active = false;
  }

  // ── kaleido segments ────────────────────────────────────
  let kalSegs = Math.round(KALEIDO_BASE + treb * 0.7 + mids * 0.3 + beatTrigger * 1.5);
  if (kalSegs < KALEIDO_MIN) kalSegs = KALEIDO_MIN;
  if (kalSegs > KALEIDO_MAX) kalSegs = KALEIDO_MAX;
  if (kalSegs % 2 !== 0)     kalSegs++;

  const TWO_PI   = Math.PI * 2;
  const segAngle = TWO_PI / kalSegs;
  const kalRot   = phaseAngular * 0.38 + treb * 0.025 + subBass * 0.012;

  // ── zoom / scale ────────────────────────────────────────
  const zoomBase  = 1.0 + subBass * 0.035 + beatVisualPulse * 0.30;
  const zoomSwing = 0.14 * Math.sin(phasePulse * 1.4);
  const zoom      = zoomBase + zoomSwing;

  // ── wave frequencies ────────────────────────────────────
  const radialFreq  = 2.8 + subBass * 0.40 + bass * 0.25;
  const angularFreq = 1.8 + mids * 0.25;
  const rippleFreq  = 4.8 + treb * 0.75;
  const spiralFreq  = 3.0 + air  * 0.50;

  // ── energy factors ───────────────────────────────────────
  const percFactor  = Math.min(drumCont / 10, 1);
  const tonalFactor = Math.min((mids + treb) / 12, 1);
  const auralVib    = Math.min(0.022 + 0.09 * percFactor + 0.04 * tonalFactor, 0.18);
  const auralDetail = 0.6 + 0.4 * tonalFactor;

  // ── base ring configs ───────────────────────────────────
  const ringRadii    = [0.10, 0.16, 0.24, 0.34, 0.48, 0.65, 0.85];
  const ringWidths   = [0.012, 0.015, 0.019, 0.023, 0.021, 0.018, 0.015];
  const ringStrengths= [1.1,   1.0,   0.9,   0.7,   0.55,  0.4,   0.28];

  const auralRings = [
    { r:0.17, w:0.013, s:0.95 },
    { r:0.29, w:0.013, s:1.15 },
    { r:0.41, w:0.012, s:1.05 },
    { r:0.55, w:0.012, s:0.90 },
    { r:0.70, w:0.011, s:0.75 },
  ];

  // ── pixel loop ───────────────────────────────────────────
  const pixelCount = GRID_W * GRID_H;

  for (let idx = 0; idx < pixelCount; idx++) {
    const rBase = GR[idx];

    // ── kaleido fold ──────────────────────────────────────
    let th = GTheta[idx] + kalRot;
    th = ((th % TWO_PI) + TWO_PI) % TWO_PI;
    let folded = th % segAngle;
    if (folded > segAngle * 0.5) folded = segAngle - folded;
    const thK = folded - segAngle * 0.25;
    const tSin = Math.sin(thK);
    const tCos = Math.cos(thK);

    // ── multi-layer warp field ────────────────────────────
    const w1 = 0.09 * Math.sin(5.2 * rBase - phaseWarp * 1.3);
    const w2 = 0.06 * Math.cos(13.0 * thK  + phaseWarp * 2.0);
    const w3 = 0.05 * Math.sin(9.0  * rBase + thK * 3.5 + phasePulse * 2.2);
    const w4 = 0.03 * Math.cos(4.0  * rBase * Math.sin(phaseSpiral + thK * 2.0));
    const Rw = rBase * (1 + (w1 + w2 + w3 + w4) * (0.32 + drumCont * 0.035));

    // ── tunnel depth warp ─────────────────────────────────
    const tunnelPinch = 1.0 + 0.18 * Math.sin(phaseTunnel * 0.7 + rBase * 3.5)
                             * (0.4 + subBass * 0.06 + beatTrigger * 0.3);
    const Rz = Rw * zoom * tunnelPinch;

    // ── wave composites ───────────────────────────────────
    const waveRadial  = Math.sin(radialFreq * Rz - phaseRadial);
    const angleMix    = tSin * 0.5 + tCos * 0.5;
    const waveAngular = Math.sin(angularFreq * angleMix + phaseAngular);
    const waveRipple  = Math.sin(rippleFreq  * Rz + phaseRipple);

    // ── spiral arms ───────────────────────────────────────
    const spiralArm   = Math.sin(spiralFreq * Rz + thK * 4.0 - phaseSpiral * 2.8)
                       * (0.3 + mids * 0.04 + treb * 0.03);

    // ── chrome shimmer ────────────────────────────────────
    const chrome1 = Math.sin(phaseChrome * 2.2 + rBase * 8.0 + thK * 6.0);
    const chrome2 = Math.cos(phaseChrome * 3.1 + rBase * 5.0 - thK * 4.0);
    const chromeShimmer = (chrome1 * chrome2) * (0.12 + air * 0.04 + treb * 0.03);

    let combo = waveRadial * 0.28 + waveAngular * 0.28 + waveRipple * 0.32 + spiralArm * 0.12;

    // ── hue calculation ───────────────────────────────────
    let hue = hueCenter
      + (0.22 * tSin + 0.22 * tCos) * 0.28
      + combo  * 0.025
      + centNorm * 0.20
      + beatVisualPulse * 0.10
      + chromeShimmer * 0.06;
    hue = (hue + AP.hueOffset) % 1.0;
    if (hue < 0) hue += 1.0;

    // ── saturation ───────────────────────────────────────
    const motionE = Math.min(Math.max(Math.abs(combo) * (0.32 + vol * 0.20), 0.28), 1.0);
    let sat = motionE;

    // ── base value / brightness ───────────────────────────
    let val = 0.62 + vol * 0.30 - Rz * 0.20 + Math.abs(waveRadial) * 0.18
            + chromeShimmer * 0.25;
    val = Math.max(0, Math.min(val, 1.0));

    // ── base ring system ──────────────────────────────────
    let totalRing = 0;
    for (let i = 0; i < ringRadii.length; i++) {
      const hitScale  = 0.055 + 0.07 * beatVisualPulse;
      const ringR     = ringRadii[i]
                       + 0.027 * subBass + hitScale + 0.032 * bass
                       + 0.014 * (i === 0 ? beatVisualPulse : 0);
      const wobFreq   = 6 + i * 2;
      const wobAmp    = 0.022 + 0.024 * beatTrigger;
      const ringWob   = wobAmp * Math.sin(thK * wobFreq + phaseAngular * (1 + i * 0.5));
      const rField    = ringR + ringWob;
      const wBase     = ringWidths[i] + 0.013 * vol + 0.009 * beatTrigger;
      const rw        = Math.max(wBase - 0.003 * beatVisualPulse, 0.007);
      const diff      = rBase - rField;
      const rm        = Math.exp(-(diff * diff) / (2 * rw * rw));
      totalRing += rm * ringStrengths[i];
    }

    // ── aural rings ───────────────────────────────────────
    for (let i = 0; i < auralRings.length; i++) {
      const cfg       = auralRings[i];
      const drift     = auralVib * (0.5 + i * 0.2);
      const boost     = 0.007 * beatTrigger + 0.005 * beatVisualPulse;
      const localR    = cfg.r + drift * (0.4 + 0.6 * Math.sin(phasePulse * (2.5 + i * 0.35) + thK * (9 + i * 3))) + boost;
      const localW    = cfg.w * (0.85 + 0.75 * auralDetail);
      const diff      = rBase - localR;
      const rm        = Math.exp(-(diff * diff) / (2 * localW * localW));
      const mv        = 0.45 + 1.8 * auralVib;
      const shimmerL  = 0.25 + 0.75 * tonalFactor;
      const mod       = 1 + mv * (0.5 + 0.5 * Math.sin(thK * (15 + i * 4) + phasePulse * (3.2 + i * 0.45))) * shimmerL;
      const contrib   = rm * cfg.s * mod;
      totalRing += contrib;
      val += contrib * 0.60;
      sat += contrib * 0.25;
    }

    // ── shockwave rings ───────────────────────────────────
    for (let i = 0; i < MAX_SHOCKWAVES; i++) {
      const sw = shockwaves[i];
      if (!sw.active) continue;
      const diff  = rBase - sw.r;
      const rm    = Math.exp(-(diff * diff) / (2 * sw.width * sw.width)) * sw.alpha;
      totalRing  += rm * 1.4;
      val        += rm * 1.0;
      sat        += rm * 0.45;
      hue         = (hue + rm * 0.12 + sw.hue * rm * 0.08) % 1.0;
    }

    // ── beat ring ─────────────────────────────────────────
    const beatRingR    = 0.24 + 0.18 * beatVisualPulse;
    const beatRingW    = 0.018 + 0.009 * beatTrigger;
    const bdiff        = rBase - beatRingR;
    const bRm          = Math.exp(-(bdiff * bdiff) / (2 * beatRingW * beatRingW))
                        * (0.45 + 0.55 * beatTrigger);
    totalRing += bRm;
    val       += bRm * 1.0;
    sat       += bRm * 0.40;
    hue        = (hue + bRm * 0.10) % 1.0;

    // ── pulse wave ────────────────────────────────────────
    const pw   = Math.sin(7.5 * Rz + phasePulse * 9.0);
    const pm   = Math.exp(-((pw - 1) * (pw - 1)) / 0.4) * beatTrigger * 0.4;
    totalRing += pm;

    // ── explosion flash ───────────────────────────────────
    const expM = Math.exp(-rBase * 9.0) * beatTrigger * 0.85;
    totalRing += expM;

    // ── drum spokes ───────────────────────────────────────
    const spoke     = Math.max(Math.cos(thK * 18 + phaseAngular * 2.6), 0)
                     * drumCont * 0.18 * Math.exp(-rBase * 2.2);
    val  += spoke * 0.45;
    sat  += spoke * 0.14;
    totalRing += spoke * 0.4;

    // ── high-freq sparkle ─────────────────────────────────
    const sparkle = Math.pow(Math.max(Math.sin(thK * 31 + phaseChrome * 5.0 + rBase * 12), 0), 8)
                   * (air * 0.08 + treb * 0.05);
    val  += sparkle * 1.2;
    sat  += sparkle * 0.30;
    totalRing += sparkle * 0.5;

    // ── spiral glow layer ─────────────────────────────────
    const spiralGlow = Math.exp(-Math.abs(Math.sin(thK * 6 - phaseSpiral * 1.5 + rBase * 5)) * 6)
                      * (0.08 + mids * 0.025);
    val  += spiralGlow * 0.6;
    sat  += spiralGlow * 0.15;

    // ── tunnel glow ───────────────────────────────────────
    const tunnel = 0.28 * Math.exp(-Rw * 1.15) * (0.65 + vol * 0.28 + drumCont * 0.12);
    val      += tunnel;
    totalRing += tunnel * 0.35;

    // ── clamp totalRing ───────────────────────────────────
    if (totalRing > 5.0) totalRing = 5.0;

    // ── hue shift from rings ──────────────────────────────
    hue = (hue + totalRing * 0.10 * AP.hueShiftScale) % 1.0;

    // ── final brightness ──────────────────────────────────
    val = Math.min(val + totalRing * 0.85 + AP.valBoost, 2.0);

    // ── center glow ───────────────────────────────────────
    const cGlow = Math.exp(-rBase * 4.6)
                 * (0.35 + vol * 0.22 + beatTrigger * 0.70 + drumCont * 0.07);
    val = Math.min(val + cGlow, 2.0);

    // ── clamp + HSV → RGB ─────────────────────────────────
    const vC  = Math.max(0, Math.min(val, 1.0));
    const sC  = Math.pow(Math.max(0, Math.min(sat, 1.0)), AP.satPower);
    const [r, g, b] = hsvToRgb(hue < 0 ? hue + 1 : hue % 1.0, sC, vC);

    const px = idx * 4;
    gridPixels[px]     = r * 255 | 0;
    gridPixels[px + 1] = g * 255 | 0;
    gridPixels[px + 2] = b * 255 | 0;
    gridPixels[px + 3] = 255;
  }

  // ── blit pixel grid → screen ─────────────────────────────
  gridCtx.putImageData(gridImageData, 0, 0);

  // ── bloom pass (canvas blur + additive overlay) ───────────
  const bloomStr = 0.05 + vol * 0.08 + beatTrigger * 0.18 + subBass * 0.02;
  if (bloomStr > 0.03) {
    bloomCtx.clearRect(0, 0, SCREEN_W, SCREEN_H);
    bloomCtx.filter = `blur(${Math.round(3 + beatTrigger * 8 + subBass * 1.5)}px)`;
    bloomCtx.drawImage(gridCanvas, 0, 0, SCREEN_W, SCREEN_H);
    bloomCtx.filter = "none";

    mainCtx.drawImage(gridCanvas, 0, 0, SCREEN_W, SCREEN_H);
    mainCtx.save();
    mainCtx.globalCompositeOperation = "screen";
    mainCtx.globalAlpha = Math.min(bloomStr, 0.55);
    mainCtx.drawImage(bloomCanvas, 0, 0);
    mainCtx.restore();
  } else {
    mainCtx.drawImage(gridCanvas, 0, 0, SCREEN_W, SCREEN_H);
  }

  // ── canvas-space overlay layers ───────────────────────────
  drawCanvasOverlay(mainCtx, {
    vol, subBass, bass, midBass, mids, treb, air,
    beatTrigger, beatVisualPulse, beatPhase, drumCont, centNorm,
    AP,
  });
}

// ── canvas overlay (beat flash, chrome ring, glow corona) ──
function drawCanvasOverlay(ctx, f) {
  const cx = SCREEN_W * 0.5;
  const cy = SCREEN_H * 0.5;
  const minDim = Math.min(SCREEN_W, SCREEN_H);

  // ── beat flash border ─────────────────────────────────────
  let flashStr = f.beatTrigger * 2.0 + f.beatEnergy * 0.08;
  flashStr = Math.max(0, Math.min(flashStr, 10));
  if (flashStr > 0.02) {
    const alpha = Math.min(flashStr * 25, 220) / 255;
    ctx.save();
    ctx.lineWidth   = 3 + flashStr * 1.6;
    ctx.strokeStyle = `rgba(255,255,255,${alpha})`;
    ctx.strokeRect(0, 0, SCREEN_W, SCREEN_H);

    for (let i = 0; i < 3; i++) {
      const t       = (beatPhase + i / 3) % 1.0;
      const radius  = minDim * (0.2 + 0.7 * t);
      const lAlpha  = alpha * (1 - t) * 0.65;
      ctx.beginPath();
      ctx.lineWidth   = 1.8 + 3.5 * (1 - t) * flashStr * 0.10;
      ctx.strokeStyle = `rgba(255,255,255,${lAlpha})`;
      ctx.arc(cx, cy, radius, 0, Math.PI * 2);
      ctx.stroke();
    }
    ctx.restore();
  }

  // ── chrome / glow corona ring on beat ─────────────────────
  if (f.beatTrigger > 0.05) {
    const r1 = minDim * (0.35 + f.beatVisualPulse * 0.22);
    const grd = ctx.createRadialGradient(cx, cy, r1 * 0.88, cx, cy, r1 * 1.12);
    const [rC, gC, bC] = hsvToRgb(
      (phaseHue * 0.032 + f.AP.hueOffset) % 1.0, 0.9, 1.0
    );
    const cStr = `rgba(${rC*255|0},${gC*255|0},${bC*255|0},`;
    grd.addColorStop(0,   cStr + "0)");
    grd.addColorStop(0.4, cStr + (f.beatTrigger * 0.35).toFixed(3) + ")");
    grd.addColorStop(0.6, cStr + (f.beatTrigger * 0.35).toFixed(3) + ")");
    grd.addColorStop(1,   cStr + "0)");

    ctx.save();
    ctx.globalCompositeOperation = "screen";
    ctx.beginPath();
    ctx.arc(cx, cy, r1, 0, Math.PI * 2);
    ctx.lineWidth   = minDim * 0.055;
    ctx.strokeStyle = grd;
    ctx.stroke();
    ctx.restore();
  }

  // ── sub-bass radial bloom ─────────────────────────────────
  if (f.subBass > 0.5) {
    const sr  = Math.min(f.subBass / 10, 1.0);
    const grd = ctx.createRadialGradient(cx, cy, 0, cx, cy, minDim * 0.5);
    const [rS, gS, bS] = hsvToRgb((f.AP.hueOffset + 0.02) % 1, 1.0, 1.0);
    grd.addColorStop(0,   `rgba(${rS*255|0},${gS*255|0},${bS*255|0},${(sr * 0.22).toFixed(3)})`);
    grd.addColorStop(1,   `rgba(${rS*255|0},${gS*255|0},${bS*255|0},0)`);
    ctx.save();
    ctx.globalCompositeOperation = "screen";
    ctx.fillStyle = grd;
    ctx.fillRect(0, 0, SCREEN_W, SCREEN_H);
    ctx.restore();
  }

  // ── high-freq sparkles on canvas ──────────────────────────
  if (f.treb > 1.5 || f.air > 0.8) {
    const cnt = Math.floor((f.treb + f.air) * 2.5);
    ctx.save();
    ctx.globalCompositeOperation = "screen";
    for (let i = 0; i < cnt; i++) {
      const ang = Math.random() * Math.PI * 2;
      const rad = minDim * (0.1 + Math.random() * 0.45);
      const sx  = cx + Math.cos(ang) * rad;
      const sy  = cy + Math.sin(ang) * rad;
      const sz  = 1.5 + Math.random() * 3.0 * (f.treb / 8);
      const [rT, gT, bT] = hsvToRgb(
        (phaseHue * 0.032 + 0.5 + f.air * 0.1) % 1.0, 0.6, 1.0
      );
      const grd2 = ctx.createRadialGradient(sx, sy, 0, sx, sy, sz * 4);
      grd2.addColorStop(0, `rgba(${rT*255|0},${gT*255|0},${bT*255|0},0.85)`);
      grd2.addColorStop(1, `rgba(${rT*255|0},${gT*255|0},${bT*255|0},0)`);
      ctx.fillStyle = grd2;
      ctx.beginPath();
      ctx.arc(sx, sy, sz * 4, 0, Math.PI * 2);
      ctx.fill();
    }
    ctx.restore();
  }
}

// ── animation loop ─────────────────────────────────────────
let lastTime = performance.now();

function frameLoop() {
  const now   = performance.now();
  let rawDt   = (now - lastTime) / 1000;
  lastTime    = now;
  rawDt       = Math.max(0, Math.min(rawDt, 0.05));

  dtHistory[dtIndex] = rawDt;
  dtIndex = (dtIndex + 1) % dtHistory.length;
  let dt = 0;
  for (let i = 0; i < dtHistory.length; i++) dt += dtHistory[i];
  dt /= dtHistory.length;

  if ((now - lastBlockTime) / 1000 > 0.7) audioVolume *= 0.95;

  updateAudioFeatures();
  renderFrame(dt);
  requestAnimationFrame(frameLoop);
}

// ── device select helper ───────────────────────────────────
async function populateDevices() {
  const select   = document.getElementById("deviceSelect");
  const status   = document.getElementById("status");
  const startBtn = document.getElementById("startBtn");

  try {
    await navigator.mediaDevices.getUserMedia({ audio: true });
    const devices = await navigator.mediaDevices.enumerateDevices();
    const inputs  = devices.filter(d => d.kind === "audioinput");

    select.innerHTML = "";
    inputs.forEach((d, i) => {
      const opt       = document.createElement("option");
      opt.value       = d.deviceId;
      opt.textContent = d.label || `Input ${i + 1}`;
      select.appendChild(opt);
    });

    if (inputs.length === 0) {
      status.textContent  = "No audio input devices found";
      startBtn.disabled   = true;
    } else {
      status.textContent = "Pick BlackHole 2ch here for Spotify routing";
      startBtn.disabled  = false;
    }
  } catch (err) {
    console.error(err);
    status.textContent = "Permission denied for microphone";
    startBtn.disabled  = true;
  }
}

// ── startup ────────────────────────────────────────────────
window.addEventListener("load", () => {
  const startBtn = document.getElementById("startBtn");
  const select   = document.getElementById("deviceSelect");
  const status   = document.getElementById("status");

  populateDevices();
  resizeCanvas();

  startBtn.addEventListener("click", async () => {
    startBtn.disabled  = true;
    status.textContent = `Visualizer running — Palette: ${currentPalette.name}`;
    try {
      await initAudio(select.value || undefined);
      lastTime = performance.now();
      frameLoop();
    } catch (err) {
      console.error(err);
      status.textContent = "Error starting audio — see console";
      startBtn.disabled  = false;
    }
  });
});

// ── keyboard palette switching (1–8) ───────────────────────
window.addEventListener("keydown", (e) => {
  if (e.key >= "1" && e.key <= "8") {
    const idx = parseInt(e.key, 10) - 1;
    if (idx < PALETTES.length) {
      startPaletteTransition(idx);
      autoPaletteTimer = 0;
      const status = document.getElementById("status");
      if (status) status.textContent = `Visualizer running — Palette: ${PALETTES[idx].name}`;
    }
  }
});