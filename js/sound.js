// 効果音とBGM。音声ファイルは使わず、その場で合成する。
// 柔らかく聞こえるように：正弦波・三角波だけを使い、低域フィルタで角を取り、
// 立ち上がりと余韻をなだらかにして、軽い残響をかける。
// 効果音は「やわらかさ」（opts.soft 0〜1）でさらに丸くできる：音を少し低く、高い音を小さく、
// 高域を削り、立ち上がりをゆっくりに、雑音（ザッという音）を弱く、残響を少し深く

const mtof = m => 440 * 2 ** ((m - 69) / 12);

export class Sound {
  constructor(opts) {
    this.opts = opts;      // { sfx: 0〜1, bgm: 0〜1, soft: 0〜1, track: id | 'off' } への参照
    this.ctx = null;
    this.last = {};
    this.duck = 1;
    this.bgm = null;
  }

  // ブラウザの決まりで、音はタップなどの操作のあとでないと鳴らせない
  unlock() {
    if (!this.ctx) {
      const AC = window.AudioContext || window.webkitAudioContext;
      if (!AC) return false;
      const c = this.ctx = new AC();
      this.out = c.createDynamicsCompressor();
      this.out.connect(c.destination);
      this.verb = c.createConvolver();
      this.verb.buffer = this.impulse(2.4);
      this.verb.connect(this.out);
      this.sfxBus = this.bus(0.18);
      this.sfxSend = this.sfxBus.send;
      this.bgmBus = this.bus(0.45);
      this.noiseBuf = c.createBuffer(1, c.sampleRate, c.sampleRate);
      const d = this.noiseBuf.getChannelData(0);
      for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1;
      this.applyVolume();
    }
    if (this.ctx.state === 'suspended') this.ctx.resume();
    return true;
  }

  bus(reverb) {
    const g = this.ctx.createGain(), send = this.ctx.createGain();
    send.gain.value = reverb;
    g.connect(this.out);
    g.connect(send);
    send.connect(this.verb);
    g.send = send;
    return g;
  }

  impulse(sec) {
    const c = this.ctx, len = Math.floor(c.sampleRate * sec), buf = c.createBuffer(2, len, c.sampleRate);
    for (let ch = 0; ch < 2; ch++) {
      const d = buf.getChannelData(ch);
      for (let i = 0; i < len; i++) d[i] = (Math.random() * 2 - 1) * (1 - i / len) ** 3;
    }
    return buf;
  }

  applyVolume() {
    if (!this.ctx) return;
    const t = this.ctx.currentTime;
    this.sfxBus.gain.setTargetAtTime(this.opts.sfx * 0.9, t, 0.05);
    this.sfxSend.gain.setTargetAtTime(0.18 + 0.32 * this.soft, t, 0.05);   // やわらかいほど残響を深く
    this.bgmBus.gain.setTargetAtTime(this.opts.bgm * 0.55 * this.duck, t, 0.15);
  }

  get soft() { return Math.max(0, Math.min(1, this.opts.soft ?? 0)); }

  setDuck(v) { this.duck = v; this.applyVolume(); }
  suspend() { this.ctx?.suspend(); }
  resume() { this.ctx?.resume(); }

  // ===== 音の部品 =====
  // decay を指定すると、鳴らした瞬間から自然に減衰する（はじく音）。なければ dur のあいだ伸ばす
  tone(bus, { f, t, dur = 0.2, type = 'sine', gain = 0.2, attack = 0.008, decay = 0, release = 0.15, cutoff = 3000, glide = 0, detune = 0 }) {
    const c = this.ctx, o = c.createOscillator(), g = c.createGain(), lp = c.createBiquadFilter();
    const k = bus === this.sfxBus ? this.soft : 0;
    if (k) {
      detune -= 700 * k;                                       // 低く（最大で5度）
      if (f > 600) gain *= (600 / f) ** (1.2 * k);              // 高い音ほど小さく
      gain *= 1 - 0.2 * k;                                     // 全体を少し控えめに
      cutoff = Math.min(cutoff, 2500) * (1 - 0.75 * k) + 200;  // 高域を削る
      attack = Math.max(attack, 0.004 + 0.04 * k);             // 立ち上がりをゆっくり（「プチッ」を消す）
      if (decay) decay *= 1 + 0.8 * k;                          // 余韻を長く
      if (k >= 0.3 && type === 'triangle') type = 'sine';      // 角のある音色を丸い音色に
    }
    o.type = type;
    o.frequency.setValueAtTime(f, t);
    if (glide) o.frequency.exponentialRampToValueAtTime(glide, t + dur);
    o.detune.value = detune;
    lp.type = 'lowpass';
    lp.frequency.value = cutoff;
    lp.Q.value = 0.4;
    g.gain.setValueAtTime(0, t);
    g.gain.linearRampToValueAtTime(gain, t + attack);
    if (decay) g.gain.setTargetAtTime(0, t + attack, decay);
    else g.gain.setTargetAtTime(0, t + dur, release / 3);
    o.connect(lp).connect(g).connect(bus);
    o.start(t);
    o.stop(t + attack + (decay ? decay * 6 : dur + release) + 0.05);
  }

  noise(bus, { t, dur = 0.1, gain = 0.05, freq = 800, type = 'lowpass' }) {
    const c = this.ctx, s = c.createBufferSource(), f = c.createBiquadFilter(), g = c.createGain();
    const k = bus === this.sfxBus ? this.soft : 0;
    gain *= 1 - 0.9 * k;          // 雑音を弱く、こもった音に
    freq *= 1 - 0.7 * k;
    s.buffer = this.noiseBuf;
    f.type = type;
    f.frequency.value = freq;
    g.gain.setValueAtTime(gain, t);
    g.gain.setTargetAtTime(0, t, dur / 3);
    s.connect(f).connect(g).connect(bus);
    s.start(t);
    s.stop(t + dur * 2 + 0.05);
  }

  // オルゴールのような鐘の音（基音＋小さな倍音）
  bell(bus, m, t, gain = 0.15, decay = 0.35) {
    this.tone(bus, { f: mtof(m), t, gain, decay });
    const k = bus === this.sfxBus ? this.soft : 0;   // やわらかいほど、きらっとした倍音を弱く
    this.tone(bus, { f: mtof(m) * 2, t, gain: gain * 0.18 * (1 - 0.8 * k), decay: decay * 0.5 });
  }

  arp(notes, t, gap, gain = 0.14, decay = 0.35) {
    notes.forEach((m, i) => this.bell(this.sfxBus, m, t + i * gap, gain, decay));
  }

  // ===== 効果音 =====
  play(name, force = false, arg = 0) {
    if (!this.ctx || this.ctx.state !== 'running' || this.opts.sfx <= 0) return;
    const s = SFX[name];
    if (!s) return;
    const t = this.ctx.currentTime;
    if (!force && t - (this.last[name] || 0) < 0.06) return;   // 同じ音が続きすぎないように
    this.last[name] = t;
    s.play(this, t + 0.005, arg);
  }

  // ===== BGM =====
  setBgm(id) {
    this.stopBgm();
    const track = TRACKS.find(k => k.id === id);
    if (!track || !this.ctx) return;
    this.bgm = { track, song: compose(track), step: 0, next: this.ctx.currentTime + 0.1 };
    this.timer = setInterval(() => this.schedule(), 30);
  }

  stopBgm() {
    clearInterval(this.timer);
    this.bgm = null;
  }

  // 少し先までの音符を予約しておく（タイマーのずれで音が乱れないように）
  schedule() {
    const b = this.bgm;
    if (!b || !this.ctx) return;
    const stepDur = 60 / b.track.bpm / 2;
    while (b.next < this.ctx.currentTime + 0.2) {
      playStep(this, b.track, b.song, b.step, b.next, stepDur);
      b.step = (b.step + 1) % (b.song.melody.length);
      b.next += stepDur;
    }
  }
}

// ===== 効果音の一覧（22種類）。name はメニューの試聴ボタンに出る =====
export const SFX = {
  move:    { name: '移動',         play: (s, t) => s.tone(s.sfxBus, { f: mtof(84), t, gain: 0.08, decay: 0.025 }) },
  rotate:  { name: '回転',         play: (s, t) => s.tone(s.sfxBus, { f: mtof(86), glide: mtof(91), t, dur: 0.06, type: 'triangle', gain: 0.11, decay: 0.045, cutoff: 2400 }) },
  soft:    { name: 'ゆっくり落下', play: (s, t) => s.tone(s.sfxBus, { f: mtof(62), t, gain: 0.05, decay: 0.03 }) },
  hard:    { name: '一気に落下',   play: (s, t) => { s.tone(s.sfxBus, { f: 200, glide: 70, t, dur: 0.18, gain: 0.32, decay: 0.08 }); s.noise(s.sfxBus, { t, dur: 0.1, gain: 0.1, freq: 450 }); } },
  lock:    { name: '着地',         play: (s, t) => { s.tone(s.sfxBus, { f: mtof(57), t, gain: 0.12, decay: 0.045 }); s.tone(s.sfxBus, { f: mtof(64), t, gain: 0.05, decay: 0.035 }); } },
  clear1:  { name: '×1',          play: (s, t) => s.arp([79, 84], t, 0.07) },
  clear2:  { name: '×2',          play: (s, t) => s.arp([79, 84, 88], t, 0.065) },
  clear3:  { name: '×3',          play: (s, t) => s.arp([76, 79, 84, 88], t, 0.06) },
  clear4:  { name: '×4',          play: (s, t) => { s.arp([72, 76, 79, 84, 88, 91], t, 0.055, 0.15, 0.5); s.arp([96, 100], t + 0.36, 0.08, 0.05, 0.6); } },
  garbage: { name: 'せり上がり',   play: (s, t) => { s.tone(s.sfxBus, { f: 160, glide: 90, t, dur: 0.3, type: 'triangle', gain: 0.2, decay: 0.12, cutoff: 600 }); s.noise(s.sfxBus, { t, dur: 0.25, gain: 0.06, freq: 280 }); } },
  attack:  { name: '攻撃',         play: (s, t) => { s.tone(s.sfxBus, { f: 480, glide: 1100, t, dur: 0.18, type: 'triangle', gain: 0.06, decay: 0.08, cutoff: 1800 }); s.bell(s.sfxBus, 91, t + 0.12, 0.05, 0.25); } },
  levelup: { name: 'レベルアップ', play: (s, t) => s.arp([79, 83, 86, 91], t, 0.05, 0.12, 0.4) },
  rush:    { name: 'おじゃまタイム', play: (s, t) => s.arp([88, 84, 88, 84], t, 0.22, 0.12, 0.45) },
  out:     { name: '脱落',         play: (s, t) => [76, 72, 67].forEach((m, i) => s.tone(s.sfxBus, { f: mtof(m), t: t + i * 0.12, type: 'triangle', gain: 0.1, decay: 0.12, cutoff: 1500 })) },
  win:     { name: '勝利',         play: (s, t) => { s.arp([72, 76, 79], t, 0.13, 0.13, 0.4); [72, 76, 79, 84].forEach(m => s.tone(s.sfxBus, { f: mtof(m), t: t + 0.42, dur: 1.1, type: 'triangle', gain: 0.07, attack: 0.04, release: 0.9, cutoff: 1800 })); } },
  lose:    { name: 'ゲームオーバー', play: (s, t) => { [76, 74, 72].forEach((m, i) => s.tone(s.sfxBus, { f: mtof(m), t: t + i * 0.22, dur: 0.18, type: 'triangle', gain: 0.1, release: 0.3, cutoff: 1200 })); s.tone(s.sfxBus, { f: mtof(69), t: t + 0.66, dur: 0.9, type: 'triangle', gain: 0.1, attack: 0.03, release: 1, cutoff: 1000 }); } },
  pause:   { name: '一時停止',     play: (s, t) => s.arp([79, 72], t, 0.1, 0.1, 0.25) },
  resume:  { name: '再開',         play: (s, t) => s.arp([72, 79], t, 0.1, 0.1, 0.25) },
  hold:    { name: 'HOLD',         play: (s, t) => { s.tone(s.sfxBus, { f: mtof(76), glide: mtof(72), t, dur: 0.09, type: 'triangle', gain: 0.1, decay: 0.06, cutoff: 2000 }); s.tone(s.sfxBus, { f: mtof(83), t: t + 0.05, gain: 0.05, decay: 0.05 }); } },
  combo:   { name: '連続消去',     play: (s, t, n = 2) => { const up = Math.min(n, 10) - 2; s.arp([84 + up, 88 + up, 91 + up], t + 0.18, 0.05, 0.1, 0.3); } },
  tap:     { name: 'ボタン',       play: (s, t) => s.tone(s.sfxBus, { f: mtof(84), t, gain: 0.08, decay: 0.02 }) },
  start:   { name: 'スタート',     play: (s, t) => { s.arp([72, 79, 84], t, 0.09, 0.13, 0.45); [60, 67, 72].forEach(m => s.tone(s.sfxBus, { f: mtof(m), t, dur: 0.5, type: 'triangle', gain: 0.04, attack: 0.05, release: 0.6, cutoff: 1200 })); } },
};

// ===== BGM（5曲） =====
// prog はコード進行（音階の何番目を根音にするか）。メロディは seed から毎回同じものが作られる
const MAJOR = [0, 2, 4, 5, 7, 9, 11], MINOR = [0, 2, 3, 5, 7, 8, 10], DORIAN = [0, 2, 3, 5, 7, 9, 10];
export const TRACKS = [
  { id: 'soyokaze',  name: 'そよかぜ', bpm: 84,  root: 60, scale: MAJOR,  prog: [0, 4, 5, 3], arp: 'pluck', hat: false, seed: 3,  density: 0.55 },
  { id: 'yuyake',    name: 'ゆうやけ', bpm: 72,  root: 65, scale: MAJOR,  prog: [1, 4, 0, 5], arp: 'pluck', hat: false, seed: 11, density: 0.45 },
  { id: 'hoshizora', name: 'ほしぞら', bpm: 66,  root: 57, scale: MINOR,  prog: [0, 5, 2, 6], arp: 'bell',  hat: false, seed: 7,  density: 0.4 },
  { id: 'pokapoka',  name: 'ぽかぽか', bpm: 104, root: 67, scale: MAJOR,  prog: [0, 3, 4, 0], arp: 'pluck', hat: true,  seed: 21, density: 0.6 },
  { id: 'amefuri',   name: 'あめふり', bpm: 78,  root: 62, scale: DORIAN, prog: [0, 3, 0, 4], arp: 'bell',  hat: true,  seed: 5,  density: 0.5 },
];

const STEPS = 8;   // 1小節を8分音符8つで刻む

function rng(seed) {   // 決まった並びの乱数（同じ曲が毎回同じに聞こえるように）
  return () => {
    seed = (seed + 0x6d2b79f5) | 0;
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

const midiOf = (track, deg) => track.root + 12 * Math.floor(deg / 7) + track.scale[((deg % 7) + 7) % 7];

// 4小節のメロディを作り、後半は最後の小節だけ変えて、根音で終わる8小節にする
function compose(track) {
  const r = rng(track.seed);
  const bar = (b, cur, end) => {
    const c = track.prog[b % 4] + 7, out = [];
    for (let s = 0; s < STEPS; s++) {
      const strong = s % 4 === 0;
      if (end && s === 0) { cur = c; out.push(cur); continue; }
      if (end && s > 2) { out.push(null); continue; }
      if (r() > (strong ? 0.92 : track.density)) { out.push(null); continue; }
      const cands = s % 2 === 0 ? [c, c + 2, c + 4, c + 7, c - 3] : [cur - 2, cur - 1, cur + 1, cur + 2];
      cands.sort((a, b2) => Math.abs(a - cur) - Math.abs(b2 - cur));
      cur = cands[Math.floor(r() * Math.min(3, cands.length))];
      cur = Math.max(5, Math.min(14, cur));
      out.push(cur);
    }
    return { notes: out, cur };
  };
  let cur = track.prog[0] + 9;
  const a = [];
  for (let b = 0; b < 4; b++) { const x = bar(b, cur, false); a.push(...x.notes); cur = x.cur; }
  const tail = bar(3, cur, true).notes;
  return { melody: [...a, ...a.slice(0, STEPS * 3), ...tail] };
}

const ARP = [0, 2, 1, 2, 0, 2, 1, 2];
function playStep(s, track, song, step, t, sd) {
  const bus = s.bgmBus, barIdx = Math.floor(step / STEPS), st = step % STEPS;
  const c = track.prog[barIdx % 4];
  const chord = [c, c + 2, c + 4];

  if (st === 0) {          // やわらかいパッド（小節の頭で和音を伸ばす）
    for (const d of chord) for (const det of [-7, 7]) {
      s.tone(bus, { f: mtof(midiOf(track, d)), t, dur: sd * STEPS * 0.9, type: 'triangle', gain: 0.022, attack: 0.35, release: 0.8, cutoff: 900, detune: det });
    }
  }
  if (st === 0 || st === 4) {   // ベース
    s.tone(bus, { f: mtof(midiOf(track, c) - 12), t, gain: 0.13, decay: sd * 1.6, cutoff: 500 });
  }
  if (track.arp === 'pluck') {  // 分散和音
    s.tone(bus, { f: mtof(midiOf(track, chord[ARP[st]])), t, type: 'triangle', gain: 0.035, decay: 0.18, cutoff: 1400 });
  } else if (st % 3 === 0) {
    s.bell(bus, midiOf(track, chord[ARP[st]]) + 12, t, 0.03, 0.5);
  }
  if (track.hat && st % 2 === 1) s.noise(bus, { t, dur: 0.03, gain: 0.012, freq: 7000, type: 'highpass' });

  const m = song.melody[step];  // メロディ（次の音まで、最大2拍のばす）
  if (m !== null) {
    let len = 1;
    while (len < 4 && song.melody[(step + len) % song.melody.length] === null) len++;
    s.tone(bus, { f: mtof(midiOf(track, m)), t, dur: sd * len * 0.85, type: track.arp === 'bell' ? 'sine' : 'triangle', gain: 0.06, attack: 0.03, release: 0.25, cutoff: 1800 });
  }
}
