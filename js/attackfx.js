// おじゃまを送ったときの演出。画面全体に重ねたキャンバスに、送った盤面から受け取る盤面へ飛ぶものを描く
// 種類を足すときは STYLES に1行足し、draw の中に描き方を書く

export const STYLES = [
  { id: 'none',  name: 'なし' },
  { id: 'text',  name: '文字だけ' },
  { id: 'orb',   name: '光の玉' },
  { id: 'comet', name: '流れ星' },
  { id: 'beam',  name: 'ビーム' },
];

const MAX_SHOTS = 40;   // 同時に飛ばす数の上限（重くならないように）
const FLY = 520;        // 飛ぶ時間(ms)

export class AttackFx {
  constructor(canvas) {
    this.cv = canvas;
    this.ctx = canvas.getContext('2d');
    this.shots = [];
    this.resize();
  }

  resize() {
    const d = window.devicePixelRatio || 1;
    this.w = window.innerWidth;
    this.h = window.innerHeight;
    this.cv.width = Math.round(this.w * d);
    this.cv.height = Math.round(this.h * d);
    this.ctx.setTransform(d, 0, 0, d, 0, 0);
  }

  clear() {
    this.shots = [];
    this.ctx.clearRect(0, 0, this.w, this.h);
  }

  // from, to: 盤面の画面上の位置（getBoundingClientRect）。onHit は届いたときに呼ばれる
  send(style, from, to, n, onHit) {
    if (style === 'none' || style === 'text' || this.shots.length >= MAX_SHOTS) { if (style !== 'none') onHit?.(); return; }
    const a = { x: from.left + from.width / 2, y: from.top + from.height * 0.45 };
    const b = { x: to.left + to.width / 2, y: to.top + to.height * 0.45 };
    // 弧を描いて飛ぶよう、途中の点を横にずらす
    const mid = { x: (a.x + b.x) / 2 + (b.y - a.y) * 0.25, y: (a.y + b.y) / 2 - Math.abs(b.x - a.x) * 0.25 - 40 };
    const count = style === 'orb' ? Math.min(n, 6) : 1;
    for (let k = 0; k < count; k++) {
      this.shots.push({ style, a, b, mid, n, t: -k * 70, life: style === 'beam' ? 420 : FLY, hit: k === count - 1 ? onHit : null, trail: [] });
    }
  }

  update(dt) {
    for (const s of this.shots) {
      s.t += dt;
      if (s.hit && s.t >= (s.style === 'beam' ? 120 : s.life)) { s.hit(); s.hit = null; }
    }
    this.shots = this.shots.filter(s => s.t < s.life + 220);
  }

  draw(theme) {
    const c = this.ctx;
    c.clearRect(0, 0, this.w, this.h);
    for (const s of this.shots) {
      if (s.t < 0) continue;
      const p = Math.min(1, s.t / s.life);
      const size = 7 + Math.min(s.n, 8) * 2.2;
      if (s.style === 'beam') {
        // まっすぐな光線：一瞬で伸び、太さが増してから消える
        const grow = Math.min(1, s.t / 120), fade = s.t > s.life ? 0 : 1 - Math.max(0, (s.t - 120) / (s.life - 120));
        const x = s.a.x + (s.b.x - s.a.x) * grow, y = s.a.y + (s.b.y - s.a.y) * grow;
        c.lineCap = 'round';
        c.globalAlpha = 0.45 * fade;
        c.strokeStyle = theme.acc;
        c.lineWidth = size * 1.6;
        line(c, s.a, x, y);
        c.globalAlpha = 0.95 * fade;
        c.strokeStyle = '#fff';
        c.lineWidth = size * 0.45;
        line(c, s.a, x, y);
        c.globalAlpha = 1;
        continue;
      }
      const e = ease(p), pt = bezier(s.a, s.mid, s.b, e);
      if (s.t > s.life) {        // 届いたあと：小さくはじける輪
        const q = (s.t - s.life) / 220;
        c.globalAlpha = 1 - q;
        c.strokeStyle = theme.acc;
        c.lineWidth = 3 * (1 - q) + 1;
        c.beginPath(); c.arc(s.b.x, s.b.y, size * (1 + q * 2.5), 0, Math.PI * 2); c.stroke();
        c.globalAlpha = 1;
        continue;
      }
      if (s.style === 'comet') {  // 流れ星：通った跡が尾になる
        s.trail.push(pt);
        if (s.trail.length > 16) s.trail.shift();
        s.trail.forEach((q, i) => {
          const k = (i + 1) / s.trail.length;
          c.globalAlpha = k * 0.6;
          c.fillStyle = theme.acc;
          c.beginPath(); c.arc(q.x, q.y, size * k, 0, Math.PI * 2); c.fill();
        });
        c.globalAlpha = 1;
      }
      glow(c, pt.x, pt.y, size, theme.acc);
    }
  }
}

function line(c, a, x, y) { c.beginPath(); c.moveTo(a.x, a.y); c.lineTo(x, y); c.stroke(); }
const ease = p => 1 - (1 - p) ** 3;
function bezier(a, m, b, t) {
  const u = 1 - t;
  return { x: u * u * a.x + 2 * u * t * m.x + t * t * b.x, y: u * u * a.y + 2 * u * t * m.y + t * t * b.y };
}
function glow(c, x, y, r, color) {
  const g = c.createRadialGradient(x, y, 0, x, y, r * 1.8);
  g.addColorStop(0, '#fff');
  g.addColorStop(0.35, color);
  g.addColorStop(1, 'rgba(255,255,255,0)');
  c.fillStyle = g;
  c.beginPath(); c.arc(x, y, r * 1.8, 0, Math.PI * 2); c.fill();
}
