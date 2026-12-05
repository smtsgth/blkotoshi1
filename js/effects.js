import { colorOf } from './render.js';
// 演出。盤面1つごとに Effects を1つ持つ。位置や大きさはマス単位で持ち、描くときに拡大する
// opts は設定オブジェクトへの参照なので、途中でオン・オフしてもすぐ反映される

export const FX_OPTIONS = [
  { key: 'flash',     label: 'ライン消しの光' },
  { key: 'particles', label: 'はじける粒' },
  { key: 'shake',     label: '画面のゆれ' },
  { key: 'text',      label: '文字の演出' },
  { key: 'vibe',      label: 'スマホの振動' },
];

export function defaultFx() {
  let reduce = false;
  try { reduce = matchMedia('(prefers-reduced-motion: reduce)').matches; } catch (e) { /* 判定できなければ通常 */ }
  return { flash: true, particles: !reduce, shake: !reduce, text: true, vibe: true, atkShake: reduce ? 0 : 1 };
}

const GRAVITY = 26;   // 粒の重力（マス/秒²）
const MAX_ITEMS = 700;
// おじゃまのときの揺れの強さ（opts.atkShake に入る値）
export const ATTACK_SHAKE = [
  { v: 0,   name: 'なし' },
  { v: 0.5, name: '弱い' },
  { v: 1,   name: 'ふつう' },
  { v: 1.8, name: '強い' },
]; // 同時に出す演出の上限（重くならないように）

// 消した行数ごとの演出。数字を変えれば強さを調整できる
//  flash: 光の色  beam: 光が中央から広がる  sweep: 光の帯が横切る  ring: 衝撃波の輪
//  dots: 1マスあたりの粒の数  speed: 粒の勢い  stars: きらめき  confetti: 紙吹雪
//  glow: 盤面全体が光る時間(ms)  shake: ゆれの強さ  text: 文字の大きさ  pop: 文字が弾む
const TIERS = [
  null,
  { flash: 'white', life: 300, beam: false, sweep: false, ring: false, dots: 1, speed: 0.8,  stars: 0,  confetti: 0,  glow: 0,   shake: 0,    text: 1.1, pop: false, tone: 'ink' },
  { flash: 'white', life: 380, beam: true,  sweep: false, ring: false, dots: 2, speed: 1.0,  stars: 0,  confetti: 0,  glow: 0,   shake: 0.1,  text: 1.4, pop: true,  tone: 'ink' },
  { flash: 'acc',   life: 450, beam: true,  sweep: true,  ring: true,  dots: 3, speed: 1.25, stars: 6,  confetti: 0,  glow: 0,   shake: 0.22, text: 1.7, pop: true,  tone: 'acc' },
  { flash: 'acc',   life: 600, beam: true,  sweep: true,  ring: true,  dots: 4, speed: 1.5,  stars: 14, confetti: 45, glow: 750, shake: 0.4,  text: 2.1, pop: true,  tone: 'acc' },
];
const TYPES = ['I', 'O', 'T', 'S', 'Z', 'J', 'L'];
const pick = a => a[Math.floor(Math.random() * a.length)];

export class Effects {
  constructor(opts) {
    this.opts = opts;
    this.items = [];
    this.onCallout = null;  // (消した行数, 連続回数) => void
    this.shakeT = 0;
    this.shakeMag = 0;
  }

  onLock({ cells, rows, colors, cleared, hard, combo = 0 }) {
    const o = this.opts;
    if (o.flash) this.items.push({ kind: 'land', cells, t: 0, life: 180 });
    if (hard) this.kick(0.12);
    if (!cleared) return;

    const tier = TIERS[Math.min(cleared, 4)];
    const top = Math.min(...rows), bottom = Math.max(...rows) + 1, mid = (top + bottom) / 2;
    const room = this.items.length < MAX_ITEMS;

    if (o.flash) {
      this.items.push({ kind: 'row', rows, tier, t: 0, life: tier.life });
      if (tier.sweep) this.items.push({ kind: 'sweep', top, bottom, t: 0, life: 380 });
      if (tier.ring) this.items.push({ kind: 'ring', y: mid, big: cleared >= 4, t: 0, life: 520 });
      if (tier.glow) this.items.push({ kind: 'glow', t: 0, life: tier.glow });
    }
    if (o.particles && room) {
      const rainbow = cleared >= 4;
      for (const y of rows) for (let x = 0; x < colors[y].length; x++) for (let k = 0; k < tier.dots; k++) {
        this.items.push({
          kind: 'dot', type: rainbow ? pick(TYPES) : colors[y][x], x: x + 0.5, y: y + 0.5,
          vx: (Math.random() - 0.5) * 10 * tier.speed, vy: (-Math.random() * 9 - 3) * tier.speed,
          t: 0, life: 650 + Math.random() * 350 * tier.speed,
        });
      }
      for (let i = 0; i < tier.stars; i++) {
        this.items.push({ kind: 'star', x: Math.random() * 10, y: top + Math.random() * (bottom - top), vy: -2 - Math.random() * 3, size: 0.3 + Math.random() * 0.35, t: 0, life: 700 + Math.random() * 500 });
      }
      for (let i = 0; i < tier.confetti; i++) {
        this.items.push({
          kind: 'conf', type: pick(TYPES), x: Math.random() * 10, y: -1 - Math.random() * 4,
          vx: (Math.random() - 0.5) * 2, vy: 2 + Math.random() * 3, rot: Math.random() * 6, vr: (Math.random() - 0.5) * 12,
          phase: Math.random() * 6, t: 0, life: 1500 + Math.random() * 600,
        });
      }
    }
    // 消した行数と連続回数は、盤面の外（横）に出す。表示は画面側（onCallout）に任せる
    if (o.text) this.onCallout?.(cleared, combo);
    this.kick(tier.shake);
  }

  // おじゃまを送ったとき（送った側）と、届いたとき（受け取った側）
  sent(n, to) { this.say(`${to}へ +${n}`, 'acc', 0.7, true); }
  hit(n) {
    if (this.opts.flash) this.items.push({ kind: 'ring', y: null, big: n >= 4, t: 0, life: 420 });
    this.kick((0.12 + Math.min(n, 8) * 0.03) * (this.opts.atkShake ?? 1));   // おじゃまが届いたとき
  }

  onGarbage(n) {
    this.kick(0.25 * (this.opts.atkShake ?? 1));   // おじゃまがせり上がったとき
    if (this.opts.text) this.say(`おじゃま +${n}`, 'acc', 0.8);
  }

  // 文字は重ならないよう、前の文字を上へずらす。同時に出すのは3つまで
  say(text, tone = 'ink', size = 1, pop = false) {
    if (!this.opts.text) return;
    const texts = this.items.filter(it => it.kind === 'text');
    for (const it of texts) it.lift += 1.3 * size;
    if (texts.length >= 3) this.items.splice(this.items.indexOf(texts[0]), 1);
    this.items.push({ kind: 'text', text, tone, size, pop, lift: 0, t: 0, life: 1000 });
  }

  kick(m) {
    if (!this.opts.shake || !m) return;
    this.shakeMag = Math.max(this.shakeT > 0 ? this.shakeMag : 0, m);
    this.shakeT = 220 + m * 400;   // 強いゆれほど長く
  }

  update(dt) {
    this.shakeT = Math.max(0, this.shakeT - dt);
    const sec = dt / 1000;
    for (const it of this.items) {
      it.t += dt;
      if (it.kind === 'dot') { it.vy += GRAVITY * sec; it.x += it.vx * sec; it.y += it.vy * sec; }
      else if (it.kind === 'star') { it.y += it.vy * sec; }
      else if (it.kind === 'conf') {
        it.vy = Math.min(it.vy + 4 * sec, 5);                      // ゆっくり舞い落ちる
        it.x += (it.vx + Math.sin(it.t / 200 + it.phase) * 1.5) * sec;
        it.y += it.vy * sec;
        it.rot += it.vr * sec;
      }
    }
    this.items = this.items.filter(it => it.t < it.life);
  }

  // 画面のゆれ（ピクセル）
  offset(cell) {
    if (!this.opts.shake || this.shakeT <= 0) return [0, 0];
    const m = this.shakeMag * cell * Math.min(1, this.shakeT / 220);
    return [(Math.random() - 0.5) * 2 * m, (Math.random() - 0.5) * 2 * m];
  }

  draw(ctx, cell, theme, cols, rows) {
    for (const it of this.items) {
      const p = it.t / it.life;
      if (it.kind === 'row') {
        // 消えた行が光る。2行以上は中央から上下に広がる
        ctx.globalAlpha = 0.85 * (1 - p);
        ctx.fillStyle = it.tier.flash === 'acc' ? theme.acc : '#fff';
        const h = it.tier.beam ? cell * (0.25 + 0.75 * Math.min(1, p * 5)) : cell;
        for (const y of it.rows) ctx.fillRect(0, y * cell + (cell - h) / 2, cols * cell, h);
        if (it.tier.flash === 'acc') {   // 中心は白く
          ctx.fillStyle = '#fff';
          for (const y of it.rows) ctx.fillRect(0, y * cell + cell * 0.38, cols * cell, cell * 0.24);
        }
        ctx.globalAlpha = 1;
      } else if (it.kind === 'sweep') {
        // 光の帯が左から右へ横切る
        const x = (p * 1.3 - 0.15) * cols * cell, w = cell * 2.2;
        const g = ctx.createLinearGradient(x - w, 0, x + w, 0);
        g.addColorStop(0, 'rgba(255,255,255,0)');
        g.addColorStop(0.5, 'rgba(255,255,255,.9)');
        g.addColorStop(1, 'rgba(255,255,255,0)');
        ctx.fillStyle = g;
        ctx.fillRect(x - w, it.top * cell, w * 2, (it.bottom - it.top) * cell);
      } else if (it.kind === 'ring') {
        // 消えた行の中心から広がる衝撃波
        const r = (0.6 + p * cols * (it.big ? 1.1 : 0.7)) * cell;
        ctx.globalAlpha = 1 - p;
        ctx.strokeStyle = theme.acc;
        ctx.lineWidth = Math.max(1, cell * (it.big ? 0.5 : 0.3) * (1 - p));
        ctx.beginPath();
        ctx.arc(cols * cell / 2, (it.y ?? rows / 2) * cell, r, 0, Math.PI * 2);
        ctx.stroke();
        ctx.globalAlpha = 1;
      } else if (it.kind === 'glow') {
        // 盤面全体がふわっと光り、縁が輝く
        ctx.globalAlpha = 0.28 * (1 - p);
        ctx.fillStyle = theme.acc;
        ctx.fillRect(0, 0, cols * cell, rows * cell);
        ctx.globalAlpha = 1 - p;
        const lw = cell * 0.5 * (1 - p);
        ctx.lineWidth = lw;
        ctx.strokeStyle = theme.acc;
        ctx.strokeRect(lw / 2, lw / 2, cols * cell - lw, rows * cell - lw);
        ctx.globalAlpha = 1;
      } else if (it.kind === 'star') {
        // 4つ角のきらめき
        const sz = it.size * cell * Math.sin(Math.PI * p);
        const cx = it.x * cell, cy = it.y * cell;
        ctx.fillStyle = '#fff';
        ctx.globalAlpha = 0.95;
        ctx.beginPath();
        ctx.moveTo(cx, cy - sz); ctx.quadraticCurveTo(cx, cy, cx + sz, cy);
        ctx.quadraticCurveTo(cx, cy, cx, cy + sz); ctx.quadraticCurveTo(cx, cy, cx - sz, cy);
        ctx.quadraticCurveTo(cx, cy, cx, cy - sz);
        ctx.fill();
        ctx.globalAlpha = 1;
      } else if (it.kind === 'conf') {
        // 紙吹雪
        ctx.save();
        ctx.globalAlpha = p > 0.8 ? (1 - p) / 0.2 : 1;
        ctx.translate(it.x * cell, it.y * cell);
        ctx.rotate(it.rot);
        ctx.fillStyle = theme.blocks[it.type];
        ctx.fillRect(-cell * 0.18, -cell * 0.09 * Math.abs(Math.cos(it.rot * 1.7)) - 0.5, cell * 0.36, cell * 0.18 * Math.abs(Math.cos(it.rot * 1.7)) + 1);
        ctx.restore();
      } else if (it.kind === 'land') {
        ctx.fillStyle = `rgba(255,255,255,${0.55 * (1 - p)})`;
        for (const [x, y] of it.cells) if (y >= 0) ctx.fillRect(x * cell, y * cell, cell, cell);
      } else if (it.kind === 'dot') {
        const s = cell * 0.28 * (1 - p * 0.6);
        ctx.globalAlpha = 1 - p * p;
        ctx.fillStyle = colorOf(it.type, theme);
        ctx.fillRect(it.x * cell - s / 2, it.y * cell - s / 2, s, s);
        ctx.globalAlpha = 1;
      } else if (it.kind === 'text') {
        const px = Math.max(12, cell * 1.15 * it.size);
        const y = (rows * 0.42 - it.lift - p * 2.2) * cell;
        // 弾む文字：大きく出て、少し縮んでから元の大きさに落ち着く
        const k = !it.pop ? 1 : it.t < 120 ? 1.8 - 0.95 * (it.t / 120) : it.t < 220 ? 0.85 + 0.15 * ((it.t - 120) / 100) : 1;
        ctx.save();
        ctx.translate(cols * cell / 2, y);
        ctx.scale(k, k);
        ctx.translate(-cols * cell / 2, -y);
        ctx.globalAlpha = p < 0.7 ? 1 : (1 - p) / 0.3;
        ctx.font = `800 ${px}px "M PLUS Rounded 1c", system-ui, sans-serif`;
        ctx.textAlign = 'center';
        ctx.textBaseline = 'middle';
        ctx.lineJoin = 'round';
        ctx.lineWidth = px * 0.22;
        ctx.strokeStyle = '#fff';
        ctx.strokeText(it.text, cols * cell / 2, y);
        ctx.fillStyle = it.tone === 'acc' ? theme.acc : theme.ink;
        ctx.fillText(it.text, cols * cell / 2, y);
        ctx.restore();
        ctx.globalAlpha = 1;
      }
    }
  }
}
