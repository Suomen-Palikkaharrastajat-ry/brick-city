import './main.css'
import { initBricksRuntime } from './vendor/packages/brick-frame-viewport/runtime/initBricksRuntime.js'
import { initSnapshots } from './vendor/packages/brick-frame-viewport/runtime/snapshot.js'
import { initThumbnails } from './vendor/packages/brick-frame-viewport/runtime/thumbnail-pipeline.js'
import { setupGamepad } from './vendor/packages/brick-frame-game/runtime/gamepad.js'
import { createQrCameraScanner } from './vendor/packages/brick-frame-game/runtime/qr-camera-scanner.js'
import { setupBuilderShare } from './vendor/packages/brick-frame-game/runtime/builder-share.js'
import {
  postClubSessionState,
  readClubVisitorFromUrl,
} from './vendor/packages/brick-frame-game/runtime/club-bridge.js'
import {
  decodeHashToByteArray,
  readAudioMuted,
  readLanguage,
  setupGameRuntime,
} from './vendor/packages/brick-frame-game/runtime/game-runtime.js'
import { DEFAULT_SIGNALING_URL } from './vendor/packages/brick-frame-game/runtime/share.js'
import { initWebglRelease } from './vendor/packages/brick-frame-viewport/runtime/webgl-release.js'
import { initWebglRecovery, SELF_RECOVERY_ATTRIBUTE } from './vendor/packages/brick-frame-viewport/runtime/webgl-recovery.js'
import { initCrashGuard } from './vendor/packages/brick-frame-game/runtime/crash-guard.js'
import { createNotice } from './vendor/packages/brick-frame-game/runtime/notice.js'
import { installBufferCache } from './vendor/packages/brick-frame-viewport/runtime/webgl-buffer-cache.js'
import {
  clearLegacyQualityTier,
  detectInitialQuality,
  initQualityMonitor,
  readQualityMode,
} from './vendor/packages/brick-frame-game/runtime/quality-monitor.js'
import { createAudioEngine } from './audio.js'
import {
  createCitySyncManager,
  isRoomHostedLocally,
  parseCityRoomFromHash,
  readCachedRoomCity,
  readStoredCityJson,
  readStoredCitySavedAt,
  roomShareHash,
} from './city-sync.js'
import { Elm } from './src/Main.elm'

const ldrawBase = import.meta.env.VITE_LDRAW_BASE || 'https://catalog.palikkaharrastajat.fi/raw'
const indicesBase = import.meta.env.VITE_LDRAW_INDICES_BASE || 'https://catalog.palikkaharrastajat.fi/indices'
const signalingUrl = (import.meta.env.VITE_SIGNALING_URL || DEFAULT_SIGNALING_URL).replace(/\/+$/, '')

document.documentElement.lang = readLanguage()

const coarsePointer =
  typeof window.matchMedia === 'function' && window.matchMedia('(pointer: coarse)').matches

// The boot guard (crash-guard.js): when the previous page did not end
// normally (iOS killed it, most likely for memory, and reloaded it), this
// load starts in safe mode: the `Low` tier (smaller canvas, fewer edges) and
// undrawn meshes freed sooner. One load only; the next normal start is back to
// the saved tier.
const crashGuard = await initCrashGuard({
  storageKey: 'palikkakehys.city.session',
  channelName: 'palikkakehys.city.guard',
  logPrefix: '[brick-city]',
})
const safeMode = crashGuard.safeMode
const notice = createNotice()
const english = () => readLanguage().startsWith('en')

// Adaptive graphics quality (`Game.Quality`): saved user preference (`auto`
// or fixed tier), or hardware heuristics in `auto`. Remove the legacy
// auto-persisted tier key so players previously stuck at `low` start fresh.
const QUALITY_MODE_STORAGE_KEY = 'palikkakehys.city.qualityMode'
clearLegacyQualityTier({ storageKey: 'palikkakehys.city.qualityTier' })
const initialQualityMode = readQualityMode({ storageKey: QUALITY_MODE_STORAGE_KEY })
const initialQuality = detectInitialQuality({ modeStorageKey: QUALITY_MODE_STORAGE_KEY, safeMode })
const devicePixelRatio = Math.min(2, Math.max(1, window.devicePixelRatio || 1))

const initialHash = window.location.hash ?? ''
const initialRoomId = parseCityRoomFromHash(initialHash)
const savedAudioMuted = readAudioMuted('city')
const audioEngine = createAudioEngine(savedAudioMuted)

// elm-explorations/webgl never frees the GPU buffers of a mesh it has drawn,
// and City keeps its lot meshes (`City.Mesh.MeshCache`) for the whole session.
// The build swaps in a cache that frees the buffers of meshes left undrawn
// (frustum-culled lots, a closed main-menu preview; webgl-buffer-cache.js,
// webgl-kernel-patch.mjs); it has to be in place before the first canvas.
// Default sweep timings on every tier: culled lots come back into view often
// when orbiting, and re-uploading them is the cost a tighter sweep would add.
// Only safe mode after a crash frees them sooner.
installBufferCache(globalThis, safeMode ? { idleSweeps: 3 } : {})

const runtime = initBricksRuntime({
  elm: Elm.Main,
  node: document.getElementById('app'),
  mode: 'viewer',
  ldrawBase,
  indicesBase,
  ldrawFallbackBase: import.meta.env.VITE_LDRAW_FALLBACK_BASE || '/raw',
  defaultModel: '',
  loadModelInJs: false,
  extraFlags: {
    coarsePointer,
    qualityMode: initialQualityMode,
    qualityTier: initialQuality,
    devicePixelRatio,
    safeMode,
    language: readLanguage(),
    savedAudioMuted,
    savedCityJson: readStoredCityJson(),
    savedCitySavedAt: readStoredCitySavedAt(),
    initialRoomId,
    baseUrl: window.location.origin + window.location.pathname,
    predecodedInitialBytes: decodeHashToByteArray(initialHash),
  },
  initialHash,
  syncUrlHash: true,
  useWindowResize: true,
  dragDropTarget: window,
  suppressGestureTarget: window,
})

const ports = runtime.app?.ports

const qrScanner = createQrCameraScanner(ports)
let clubVisitorName = readClubVisitorFromUrl().name

setupGameRuntime(ports, {
  storagePrefix: 'city',
  audioEngine,
  qrScanner,
  onClubVisitor: (ctx) => {
    if (ctx.name) clubVisitorName = ctx.name
  },
})

setupBuilderShare(ports, {
  defaultIoFilename: 'lot.io',
  qrScanner,
})

setupGamepad(ports, {
  audioEngine,
})

// Persists explicit user quality mode changes (`setQualityMode`), keeps
// automatic step-downs session-only, and polls heap pressure. City keeps up
// to ~96 compiled lots of three meshes each in the buffer cache, so the cache's
// mesh count (`bufferCache`) would trip the phone threshold on its own; only
// the JS heap counts here. The city has no low-memory audio mode, so
// `onLowMemory` is left at its no-op default.
initQualityMonitor(ports, {
  modeStorageKey: QUALITY_MODE_STORAGE_KEY,
  safeMode,
  initialMode: initialQualityMode,
  initialTier: initialQuality,
  bufferCache: null,
})

// Free the WebGL context of a city or main-menu canvas Elm has dropped
// (webgl-release.js), so contexts do not pile up when switching views.
initWebglRelease()

// A lost WebGL context (phones drop it under memory pressure or in the
// background) on the city or main-menu canvas is recovered by a reload once
// the page is shown again, at most twice in five minutes (webgl-recovery.js):
// the city is saved to localStorage on every change and a room rejoins from
// the URL. The lot editor's draft is not saved anywhere, so a reload would
// lose it: a canvas lost inside the editor is marked self-recovering (left
// alone) and the player is told to finish the lot; leaving the editor gives
// the city a fresh canvas. This listener runs before the recovery's (both
// capture on window, registered first). The events do not bubble, hence the
// capture phase.
window.addEventListener(
  'webglcontextlost',
  (event) => {
    const canvas = event.target
    try {
      // A detached canvas was released on purpose (webgl-release.js).
      if (canvas?.isConnected && canvas.closest?.('[data-testid="lot-builder-page"]')) {
        canvas.setAttribute(SELF_RECOVERY_ATTRIBUTE, 'self')
        notice.show(
          english()
            ? 'The graphics were lost. Save or cancel the lot to continue.'
            : 'Grafiikka katosi. Tallenna tai peru kortteli jatkaaksesi.',
        )
      }
    } catch {
      // Not an element: leave it to the recovery.
    }
  },
  true,
)
initWebglRecovery({ guard: crashGuard, notice, language: readLanguage })
window.addEventListener('webglcontextlost', () => console.warn('[brick-city] WebGL context lost'), true)
window.addEventListener('webglcontextrestored', () => console.warn('[brick-city] WebGL context restored'), true)

const citySync = createCitySyncManager(ports, signalingUrl)

function reportCitySession(roomId) {
  if (roomId) {
    postClubSessionState({
      game: 'city',
      active: true,
      kind: 'city',
      code: roomId,
      hash: roomShareHash(roomId),
    })
  } else {
    postClubSessionState({ game: 'city', active: false })
  }
}

function connectToRoom(roomId) {
  if (!roomId) return
  if (isRoomHostedLocally(roomId)) {
    const cached = readCachedRoomCity(roomId) || readStoredCityJson()
    citySync.createRoom({
      roomId,
      name: clubVisitorName || 'Isäntä',
      city: cached,
    })
  } else {
    citySync.joinRoom({
      roomId,
      name: clubVisitorName || `Rakentaja ${Math.floor(Math.random() * 900 + 100)}`,
    })
  }
  reportCitySession(roomId)
}

if (initialRoomId) {
  setTimeout(() => {
    connectToRoom(initialRoomId)
  }, 60)
}

window.addEventListener('hashchange', () => {
  const nextRoom = parseCityRoomFromHash(window.location.hash ?? '')
  if (nextRoom && nextRoom !== citySync.roomId) {
    connectToRoom(nextRoom)
  }
})

ports?.storeLanguage?.subscribe((lang) => {
  document.documentElement.lang = lang
})

ports?.downloadCityFile?.subscribe(({ filename, content, mimeType }) => {
  try {
    const blob = new Blob([String(content ?? '')], {
      type: mimeType || 'text/plain;charset=utf-8',
    })
    const url = URL.createObjectURL(blob)
    const link = document.createElement('a')
    link.href = url
    link.download = filename || 'palikkakaupunki.mpd'
    document.body.appendChild(link)
    link.click()
    link.remove()
    URL.revokeObjectURL(url)
  } catch {
    // Download blocked or unavailable
  }
})

// Dedicated JSON city file picker (separate from initBricksRuntime's .ldr/.mpd/.io picker)
if (ports?.requestCityJsonImport) {
  const jsonInput = document.createElement('input')
  jsonInput.type = 'file'
  jsonInput.accept = '.json,application/json'
  jsonInput.style.display = 'none'
  document.body.appendChild(jsonInput)

  jsonInput.addEventListener('change', () => {
    const file = jsonInput.files?.[0]
    if (!file) return
    const reader = new FileReader()
    reader.onload = () => {
      ports?.cityJsonImported?.send(String(reader.result ?? ''))
    }
    reader.onerror = () => {
      ports?.cityRoomError?.send('Could not read selected JSON file.')
    }
    reader.readAsText(file)
  })

  ports.requestCityJsonImport.subscribe(() => {
    jsonInput.value = ''
    jsonInput.click()
  })
}

// Keep browser URL synced when hosting or leaving a room
ports?.createCityRoom?.subscribe(({ roomId }) => {
  if (roomId) {
    try {
      window.history.replaceState(null, '', roomShareHash(roomId))
    } catch {}
    reportCitySession(roomId)
  }
})

ports?.joinCityRoom?.subscribe(({ roomId }) => {
  if (roomId) {
    reportCitySession(roomId)
  }
})

ports?.leaveCityRoom?.subscribe(() => {
  try {
    if (parseCityRoomFromHash(window.location.hash)) {
      window.history.replaceState(null, '', '#')
    }
  } catch {}
  reportCitySession('')
})

initSnapshots(ports)
initThumbnails(ports, ldrawBase)

if (safeMode) {
  notice.show(
    english()
      ? 'The game restarted after a crash: lighter graphics for now.'
      : 'Peli käynnistyi uudelleen kaatumisen jälkeen: kevyempi grafiikka tällä kertaa.',
  )
}
