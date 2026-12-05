// Shared WebGL stage: renderer, camera, controls, flowing ribbons, glow points and HTML labels.
import * as THREE from 'three';
import { OrbitControls } from 'three/addons/controls/OrbitControls.js';

export { THREE };

const ease = (t) => (t < 0.5 ? 4 * t * t * t : 1 - Math.pow(-2 * t + 2, 3) / 2);

export class Stage {
  constructor(canvas) {
    this.canvas = canvas;
    this.renderer = new THREE.WebGLRenderer({ canvas, antialias: true, alpha: true, powerPreference: 'high-performance' });
    this.renderer.setClearColor(0x000000, 0);
    this.scene = new THREE.Scene();
    this.camera = new THREE.PerspectiveCamera(36, 1, 0.5, 2000);
    this.camera.position.set(40, 22, 58);
    this.controls = new OrbitControls(this.camera, canvas);
    this.controls.enableDamping = true;
    this.controls.dampingFactor = 0.08;
    this.controls.rotateSpeed = 0.7;
    this.controls.zoomSpeed = 0.9;
    this.controls.minDistance = 12;
    this.controls.maxDistance = 320;
    this.controls.autoRotateSpeed = 0.35;
    this.pads = { left: 0, right: 0, top: 0, bottom: 0 };
    this.size = { w: 1, h: 1 };
    this.time = 0;
    this.frameCbs = [];
    this.fly = null;
    this.res = new THREE.Vector2(1, 1);
    this._v = new THREE.Vector3();
    this.clock = new THREE.Clock();
    this._makeStars();
    window.addEventListener('resize', () => this.resize());
    this.resize();
  }

  _makeStars() {
    const n = 1800;
    const pos = new Float32Array(n * 3), col = new Float32Array(n * 3), siz = new Float32Array(n);
    let s = 7;
    const rnd = () => { s = (s * 16807) % 2147483647; return s / 2147483647; };
    for (let i = 0; i < n; i++) {
      const r = 260 + 420 * rnd(), th = Math.acos(2 * rnd() - 1), ph = 2 * Math.PI * rnd();
      pos.set([r * Math.sin(th) * Math.cos(ph), r * Math.cos(th), r * Math.sin(th) * Math.sin(ph)], i * 3);
      const warm = rnd();
      const b = 0.25 + 0.75 * Math.pow(rnd(), 3);
      col.set([b * (0.75 + 0.25 * warm), b * 0.82, b * (1.0 - 0.25 * warm)], i * 3);
      siz[i] = 1.0 + 1.8 * Math.pow(rnd(), 4);
    }
    const g = new THREE.BufferGeometry();
    g.setAttribute('position', new THREE.BufferAttribute(pos, 3));
    g.setAttribute('color', new THREE.BufferAttribute(col, 3));
    g.setAttribute('size', new THREE.BufferAttribute(siz, 1));
    const m = new THREE.ShaderMaterial({
      uniforms: { uPx: { value: 1 } },
      vertexShader: `attribute float size; attribute vec3 color; varying vec3 vC; uniform float uPx;
        void main(){ vC = color; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); gl_PointSize = size * uPx; }`,
      fragmentShader: `varying vec3 vC; void main(){ float d = length(gl_PointCoord - 0.5); gl_FragColor = vec4(vC, smoothstep(0.5, 0.1, d) * 0.8); }`,
      transparent: true, depthWrite: false, blending: THREE.AdditiveBlending,
    });
    this.stars = new THREE.Points(g, m);
    this.stars.frustumCulled = false;
    this.scene.add(this.stars);
  }

  setPads(p) { Object.assign(this.pads, p); this.resize(); }

  resize() {
    const w = this.canvas.clientWidth || window.innerWidth, h = this.canvas.clientHeight || window.innerHeight;
    this.size = { w, h };
    const pr = Math.min(window.devicePixelRatio || 1, 2);
    this.renderer.setPixelRatio(pr);
    this.renderer.setSize(w, h, false);
    this.camera.aspect = w / h;
    // shift the optical centre into the area that is not covered by the side panels
    const dx = (this.pads.right - this.pads.left) / 2, dy = (this.pads.bottom - this.pads.top) / 2;
    this.camera.setViewOffset(w, h, dx, dy, w, h);
    this.camera.updateProjectionMatrix();
    this.res.set(w, h);
    this.stars.material.uniforms.uPx.value = pr;
  }

  /** free area in CSS pixels */
  freeRect() {
    const { w, h } = this.size, p = this.pads;
    return { x: p.left, y: p.top, w: Math.max(50, w - p.left - p.right), h: Math.max(50, h - p.top - p.bottom) };
  }

  onFrame(cb) { this.frameCbs.push(cb); }

  /** camera distance at which a box of half-width wh and half-height vh (world units, facing the camera) fills the free area */
  fitDistance(wh, vh) {
    const f = this.freeRect(), t = Math.tan((this.camera.fov * Math.PI) / 360);
    return Math.max((vh / t) * (this.size.h / f.h), (wh * this.size.h) / (t * f.w));
  }

  flyTo(pos, target, dur = 1.0) {
    this.fly = { p0: this.camera.position.clone(), t0: this.controls.target.clone(), p1: pos.clone(), t1: target.clone(), t: 0, dur };
  }

  /** project a world position to CSS pixels; returns false if it is behind the camera */
  project(v, out) {
    const p = this._v.copy(v).project(this.camera);
    if (p.z > 1 || p.z < -1) return false;
    out.x = (p.x * 0.5 + 0.5) * this.size.w;
    out.y = (-p.y * 0.5 + 0.5) * this.size.h;
    out.z = p.z;
    return true;
  }

  start() {
    const loop = () => {
      requestAnimationFrame(loop);
      const dt = Math.min(this.clock.getDelta(), 0.05);
      this.time += dt;
      if (this.fly) {
        const f = this.fly;
        f.t = Math.min(1, f.t + dt / f.dur);
        const k = ease(f.t);
        this.camera.position.lerpVectors(f.p0, f.p1, k);
        this.controls.target.lerpVectors(f.t0, f.t1, k);
        if (f.t >= 1) this.fly = null;
      }
      this.controls.update();
      this.camera.updateMatrixWorld();
      for (const cb of this.frameCbs) cb(dt, this.time);
      this.renderer.render(this.scene, this.camera);
    };
    loop();
  }
}

// ------------------------------------------------------------------------------------------------
// Ribbons: camera-facing quadratic Bezier bands with a soft glow and pulses that travel from the
// start to the end of the curve (the direction of the running). One draw call for all of them.
// ------------------------------------------------------------------------------------------------
const SEG = 40;

export class Ribbons {
  constructor(stage, max = 1200) {
    this.stage = stage;
    this.max = max;
    const base = new Float32Array((SEG + 1) * 2 * 3);
    const idx = [];
    for (let i = 0; i <= SEG; i++) {
      base.set([i / SEG, -1, 0, i / SEG, 1, 0], i * 6);
      if (i < SEG) { const a = i * 2; idx.push(a, a + 1, a + 2, a + 1, a + 3, a + 2); }
    }
    const g = new THREE.InstancedBufferGeometry();
    g.setAttribute('position', new THREE.BufferAttribute(base, 3));
    g.setIndex(idx);
    const mk = (n) => new THREE.InstancedBufferAttribute(new Float32Array(max * n), n).setUsage(THREE.DynamicDrawUsage);
    this.a = { p0: mk(3), p1: mk(3), p2: mk(3), color: mk(3), param: mk(4), ext: mk(2) };
    g.setAttribute('iP0', this.a.p0); g.setAttribute('iP1', this.a.p1); g.setAttribute('iP2', this.a.p2);
    g.setAttribute('iColor', this.a.color); g.setAttribute('iParam', this.a.param); g.setAttribute('iExt', this.a.ext);
    g.instanceCount = 0;
    this.geometry = g;
    this.material = new THREE.ShaderMaterial({
      uniforms: { uRes: { value: stage.res }, uTime: { value: 0 }, uFade: { value: 1 } },
      vertexShader: `
        uniform vec2 uRes;
        attribute vec3 iP0, iP1, iP2, iColor; attribute vec4 iParam; attribute vec2 iExt;
        varying float vU, vV; varying vec3 vColor; varying vec4 vParam; varying vec2 vExt;
        void main(){
          float t = position.x;
          vec3 a = mix(iP0, iP1, t), b = mix(iP1, iP2, t);
          vec3 P = mix(a, b, t);
          vec3 T = b - a;
          vec4 c0 = projectionMatrix * modelViewMatrix * vec4(P, 1.0);
          vec4 c1 = projectionMatrix * modelViewMatrix * vec4(P + T * 0.05, 1.0);
          vec2 d = (c1.xy / max(c1.w, 1e-4) - c0.xy / max(c0.w, 1e-4)) * uRes;
          float dl = length(d);
          vec2 n = dl > 1e-6 ? vec2(-d.y, d.x) / dl : vec2(0.0, 1.0);
          c0.xy += n * position.y * (iParam.x * 3.0) / uRes * 2.0 * c0.w;
          gl_Position = c0;
          vU = t; vV = position.y; vColor = iColor; vParam = iParam; vExt = iExt;
        }`,
      fragmentShader: `
        uniform float uTime, uFade;
        varying float vU, vV; varying vec3 vColor; varying vec4 vParam; varying vec2 vExt;
        void main(){
          float v = abs(vV) * 3.0;
          float core = smoothstep(1.25, 0.55, v);
          float halo = exp(-v * v * 0.8) * 0.38;
          float pat;
          if (vParam.z > 0.5) {            // dashed: marching dashes
            float ph = fract(vU * vParam.z - uTime * 0.22 + vParam.w);
            pat = smoothstep(0.0, 0.07, ph) * smoothstep(0.58, 0.51, ph) * 0.95;
          } else {                         // solid: comet-like pulses
            float ph = fract(vU * vExt.x - uTime * 0.30 + vParam.w);
            pat = 0.55 + 1.5 * pow(ph, 7.0);
          }
          float ends = smoothstep(0.0, 0.035, vU) * smoothstep(1.0, 0.965, vU);
          float alpha = vParam.y * (core + halo) * pat * ends * uFade;
          vec3 col = mix(vColor, vec3(1.0), core * vExt.y);
          gl_FragColor = vec4(col, alpha);
        }`,
      transparent: true, depthWrite: false, depthTest: false, blending: THREE.AdditiveBlending, side: THREE.DoubleSide,
    });
    this.mesh = new THREE.Mesh(g, this.material);
    this.mesh.frustumCulled = false;
    this.mesh.renderOrder = 2;
    this.count = 0;
  }

  /** p0 -> p2 with control point p1; dash = 0 (solid) or number of dashes; pulses = number of comets */
  set(i, p0, p1, p2, color, width, alpha, dash = 0, phase = 0, pulses = 1.5, white = 0.35) {
    if (i >= this.max) return;
    const a = this.a;
    a.p0.array.set([p0.x, p0.y, p0.z], i * 3); a.p1.array.set([p1.x, p1.y, p1.z], i * 3); a.p2.array.set([p2.x, p2.y, p2.z], i * 3);
    a.color.array.set([color.r, color.g, color.b], i * 3);
    a.param.array.set([width, alpha, dash, phase], i * 4);
    a.ext.array.set([pulses, white], i * 2);
  }

  commit(count) {
    this.count = Math.min(count, this.max);
    this.geometry.instanceCount = this.count;
    for (const k in this.a) this.a[k].needsUpdate = true;
  }
}

// ------------------------------------------------------------------------------------------------
// Soft glowing points (one draw call)
// ------------------------------------------------------------------------------------------------
export class Glows {
  constructor(stage, max = 400) {
    this.max = max;
    const g = new THREE.BufferGeometry();
    this.pos = new THREE.BufferAttribute(new Float32Array(max * 3), 3).setUsage(THREE.DynamicDrawUsage);
    this.col = new THREE.BufferAttribute(new Float32Array(max * 4), 4).setUsage(THREE.DynamicDrawUsage);
    this.siz = new THREE.BufferAttribute(new Float32Array(max), 1).setUsage(THREE.DynamicDrawUsage);
    g.setAttribute('position', this.pos); g.setAttribute('aColor', this.col); g.setAttribute('aSize', this.siz);
    g.setDrawRange(0, 0);
    this.material = new THREE.ShaderMaterial({
      uniforms: { uScale: { value: 1 }, uFade: { value: 1 } },
      vertexShader: `attribute vec4 aColor; attribute float aSize; uniform float uScale; varying vec4 vC;
        void main(){ vC = aColor; vec4 mv = modelViewMatrix * vec4(position, 1.0); gl_Position = projectionMatrix * mv;
          gl_PointSize = aSize * uScale / max(-mv.z, 1.0); }`,
      fragmentShader: `varying vec4 vC; uniform float uFade;
        void main(){ float d = length(gl_PointCoord - 0.5) * 2.0; float a = exp(-d * d * 5.0) * 0.55 + smoothstep(0.22, 0.0, d) * 0.5;
          gl_FragColor = vec4(vC.rgb, a * vC.a * uFade * smoothstep(1.0, 0.75, d)); }`,
      transparent: true, depthWrite: false, depthTest: false, blending: THREE.AdditiveBlending,
    });
    this.points = new THREE.Points(g, this.material);
    this.points.frustumCulled = false;
    this.points.renderOrder = 3;
    this.geometry = g;
    this.stage = stage;
  }

  set(i, p, color, alpha, size) {
    if (i >= this.max) return;
    this.pos.array.set([p.x, p.y, p.z], i * 3);
    this.col.array.set([color.r, color.g, color.b, alpha], i * 4);
    this.siz.array[i] = size;
  }

  commit(n) {
    this.geometry.setDrawRange(0, Math.min(n, this.max));
    this.pos.needsUpdate = this.col.needsUpdate = this.siz.needsUpdate = true;
    // size in world units -> pixels
    const st = this.stage;
    this.material.uniforms.uScale.value = (st.size.h * st.renderer.getPixelRatio()) / (2 * Math.tan((st.camera.fov * Math.PI) / 360));
  }
}

// ------------------------------------------------------------------------------------------------
// HTML labels anchored to 3D positions
// ------------------------------------------------------------------------------------------------
export class Labels {
  constructor(stage, root) {
    this.stage = stage;
    this.root = root;
    this.items = new Map();
    this._o = { x: 0, y: 0, z: 0 };
    this.refDist = 70; // distance at which labels have scale 1
  }

  add(key, html, className = '') {
    let it = this.items.get(key);
    if (it) return it;
    const el = document.createElement('div');
    el.className = 'lbl ' + className;
    el.innerHTML = html;
    el.dataset.key = key;
    this.root.appendChild(el);
    it = { key, el, pos: new THREE.Vector3(), alpha: 1, scale: 1, perspective: true, minScale: 0.62, maxScale: 1.35, ax: 0, ay: 0, shown: null, lastT: '', lastO: -1, z: 0, hidden: false, sx: 0, sy: 0 };
    this.items.set(key, it);
    return it;
  }

  remove(key) {
    const it = this.items.get(key);
    if (it) { it.el.remove(); this.items.delete(key); }
  }

  clear() { for (const k of [...this.items.keys()]) this.remove(k); }

  update() {
    const st = this.stage, o = this._o, cam = st.camera;
    for (const it of this.items.values()) {
      let vis = !it.hidden && it.alpha > 0.01 && st.project(it.pos, o);
      if (vis && (o.x < -80 || o.y < -60 || o.x > st.size.w + 80 || o.y > st.size.h + 60)) vis = false;
      if (!vis) {
        if (it.shown !== false) { it.el.style.display = 'none'; it.shown = false; }
        continue;
      }
      if (it.shown !== true) { it.el.style.display = ''; it.shown = true; }
      let s = it.scale;
      if (it.perspective) {
        const d = cam.position.distanceTo(it.pos);
        s *= Math.min(it.maxScale, Math.max(it.minScale, Math.pow(this.refDist / d, it.persp || 1)));
      }
      it.sx = o.x; it.sy = o.y; it.ss = s; it.z0 = o.z;
      const t = it.anchor
        ? `translate3d(${(o.x + it.ax).toFixed(1)}px,${(o.y + it.ay).toFixed(1)}px,0) translate(${it.anchor === 'r' ? '-100%' : '0'},-50%) rotate(${it.rot || 0}deg) scale(${s.toFixed(3)})`
        : `translate3d(${(o.x + it.ax).toFixed(1)}px,${(o.y + it.ay).toFixed(1)}px,0) translate(-50%,-50%) rotate(${it.rot || 0}deg) scale(${s.toFixed(3)})`;
      if (t !== it.lastT) { it.el.style.transform = t; it.lastT = t; }
      const op = Math.round(it.alpha * 100) / 100;
      if (op !== it.lastO) { it.el.style.opacity = op; it.lastO = op; }
      const z = 1000 + Math.round((1 - o.z) * 40000) + (it.zBoost || 0);
      if (z !== it.z) { it.el.style.zIndex = z; it.z = z; }
    }
  }
}
