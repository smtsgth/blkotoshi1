// CPUの思考：置ける場所を全部試して、盤面の「良さ」が最も高い場所を選ぶ。
// 速く計算するため、盤面を「1行＝10ビットの数」の並びに置き換えて調べる
import { COLS, ROWS, SHAPES, rotateCells, setSize } from './engine.js';

// 調整できる項目の一覧。画面のスライダーはこの表から自動で作られる
export const PARAMS = [
  { key: 'step',    label: '操作の速さ',     min: 0,  max: 400,  step: 5,    unit: 'ms', hint: '移動・回転1回ごとの間隔。0にすると考えた瞬間に置く' },
  { key: 'think',   label: '考える時間',     min: 0,  max: 1500, step: 10,   unit: 'ms', hint: 'ブロックが出てから動き始めるまで' },
  { key: 'noise',   label: 'ミスのしやすさ', min: 0,  max: 3,    step: 0.05, unit: '',   hint: '大きいほど最善ではない場所に置きやすい' },
  { key: 'depth',   label: '先読み',         min: 0,  max: 32,   step: 1,    unit: '手', hint: 'この先に来るブロックを何個まで考えるか。0は今のブロックだけ' },
  { key: 'width',   label: '先読みの幅',     min: 1,  max: 32,   step: 1,    unit: '',   hint: '1手ごとに残す候補の数。大きいほど強いが計算が重くなる。先読みを深くするときは幅も大きくしないと、かえって弱くなることがある' },
  { key: 'useHold', label: 'HOLDを使う',     type: 'bool', hint: 'HOLDしたほうが良い形になるときはHOLDする（HOLDありのルールのとき）' },
  { key: 'drop',    label: '最後は一気に落とす', type: 'bool', hint: 'オフだと1段ずつ下ろす' },
  { key: 'wHeight', label: '高く積むのを嫌う', min: 0, max: 1.5, step: 0.01, unit: '', hint: '盤面全体の高さへの減点', group: '置き方の好み' },
  { key: 'wLines',  label: 'ライン消しを狙う', min: 0, max: 1.5, step: 0.01, unit: '', hint: '消したライン数への加点',   group: '置き方の好み' },
  { key: 'wTetris', label: '4行消しを狙う',    min: 0, max: 15,  step: 0.5,  unit: '', hint: '4行まとめて消すと加点。大きいほど1列あけて積み、4行消しを狙う', group: '置き方の好み' },
  { key: 'wPenta',  label: '5行消しを狙う',    min: 0, max: 15,  step: 0.5,  unit: '', hint: '5行まとめて消すと加点（5マスの棒で消せる）。5マスが出るルールのときに効く', group: '置き方の好み' },
  { key: 'wHoles',  label: '穴を嫌う',         min: 0, max: 1.5, step: 0.01, unit: '', hint: 'ブロックの下にできるすき間への減点', group: '置き方の好み' },
  { key: 'wBump',   label: 'でこぼこを嫌う',   min: 0, max: 1.5, step: 0.01, unit: '', hint: '隣の列との高さの差への減点', group: '置き方の好み' },
];

const WEIGHTS = { wHeight: 0.51, wLines: 0.76, wHoles: 0.36, wBump: 0.18 };
// 4行消しの加点は強さごとに変える
export const TETRIS_BONUS = { easy: 0, normal: 2, hard: 5, max: 10 };   // 先読みのないAIは大きくすると詰まりやすい
// 5行消しを狙うのは、5マスの棒がこの手数以内に来るときだけ（先読みを深くしても遠い先の棒はあてにしない）
const SOON = 6;
export const PENTA_BONUS = { easy: 0, normal: 2, hard: 6, max: 12 };     // 5行消しは4行消しより少し大きく
export const PRESETS = {
  easy:   { name: 'よわい',     step: 230, think: 300, noise: 1.0,  depth: 0, width: 4, useHold: false, drop: true, ...WEIGHTS, wTetris: TETRIS_BONUS.easy, wPenta: PENTA_BONUS.easy },
  normal: { name: 'ふつう',     step: 170, think: 170, noise: 0.15, depth: 0, width: 4, useHold: true,  drop: true, ...WEIGHTS, wTetris: TETRIS_BONUS.normal, wPenta: PENTA_BONUS.normal },
  hard:   { name: 'つよい',     step: 50,  think: 40,  noise: 0,    depth: 2, width: 6, useHold: true,  drop: true, ...WEIGHTS, wTetris: TETRIS_BONUS.hard, wPenta: PENTA_BONUS.hard },
  max:    { name: 'さいきょう', step: 0,   think: 0,   noise: 0,    depth: 6, width: 8, useHold: true,  drop: true, ...WEIGHTS, wTetris: TETRIS_BONUS.max, wPenta: PENTA_BONUS.max },
};

export function makeConfig(presetKey = 'normal') {
  const { name, ...cfg } = PRESETS[presetKey] || PRESETS.normal;
  return cfg;
}

// 設定がどのプリセットと同じか（どれとも違えば null ＝カスタム）
export function presetOf(cfg) {
  return Object.keys(PRESETS).find(k => PARAMS.every(p => PRESETS[k][p.key] === cfg[p.key])) || null;
}

// ===== ビット盤面 =====
let FULL = 0, builtFor = '';
const FORMS = {};
// 盤面の大きさが変わったら、形の表を作り直す
function prepare() {
  const key = COLS + 'x' + ROWS;
  if (builtFor === key) return;
  builtFor = key;
  FULL = (1 << COLS) - 1;
  for (const type of Object.keys(SHAPES)) {
    FORMS[type] = [];
    let cells = SHAPES[type].map(c => [...c]);
    for (let r = 0; r < (type === 'O' ? 1 : 4); r++) {
      const xs = cells.map(c => c[0]), ys = cells.map(c => c[1]);
      const rows = [];
      for (let dy = Math.min(...ys); dy <= Math.max(...ys); dy++) {
        rows.push([dy, cells.filter(c => c[1] === dy).reduce((m, c) => m | (1 << c[0]), 0)]);
      }
      FORMS[type].push({
        r, minX: -Math.min(...xs), maxX: COLS - 1 - Math.max(...xs),
        dys: Int8Array.from(rows.map(q => q[0])), masks: Uint16Array.from(rows.map(q => q[1])),
      });
      cells = rotateCells(cells, type);
    }
  }
}

function hits(b, form, x, y) {
  const { dys, masks } = form;
  for (let i = 0; i < dys.length; i++) {
    const py = y + dys[i];
    if (py >= ROWS) return true;
    if (py >= 0 && (b[py] & (x >= 0 ? masks[i] << x : masks[i] >> -x))) return true;
  }
  return false;
}

// いちばん上の埋まっている行（空なら ROWS）
function topRow(b) {
  let y = 0;
  while (y < ROWS && !b[y]) y++;
  return y;
}

export function toBits(board) {
  const b = new Uint16Array(ROWS);
  for (let y = 0; y < ROWS; y++) {
    let m = 0;
    for (let x = 0; x < COLS; x++) if (board[y][x] !== null) m |= 1 << x;
    b[y] = m;
  }
  return b;
}

// 置いて、そろった行を消した盤面を返す（はみ出すなら null）
function drop(b, form, x, top) {
  if (top <= 5 && hits(b, form, x, 0)) return null;
  let y = Math.max(0, top - 5);          // 積まれた山より上は当たらないので、そこから調べる（5マスのブロックは高さ5まで）
  while (!hits(b, form, x, y + 1)) y++;
  const nb = b.slice();
  for (let i = 0; i < form.dys.length; i++) {
    if (y + form.dys[i] < 0) return null;
    nb[y + form.dys[i]] |= x >= 0 ? form.masks[i] << x : form.masks[i] >> -x;
  }
  let cleared = 0;
  for (let r = 0; r < ROWS; r++) if (nb[r] === FULL) cleared++;
  if (cleared) {   // そろった行を抜いて下に詰める
    const out = new Uint16Array(ROWS);
    for (let r = ROWS - 1, w = ROWS - 1; r >= 0; r--) if (nb[r] !== FULL) out[w--] = nb[r];
    return { b: out, cleared };
  }
  return { b: nb, cleared };
}

const bitCount = m => { let n = 0; while (m) { m &= m - 1; n++; } return n; };

// small：小さな消し（4行・5行未満）の行数。減点に使う。省略時は lines から求める
function evaluate(b, lines, c, tetrises = 0, pentas = 0, small = lines - 4 * tetrises - 5 * pentas) {
  let covered = 0, holes = 0, total = 0, bump = 0;
  const h = new Array(COLS).fill(0);
  for (let y = 0; y < ROWS; y++) {
    const row = b[y];
    holes += bitCount(~row & covered & FULL);
    let fresh = row & ~covered;
    while (fresh) {
      const bit = fresh & -fresh;
      h[31 - Math.clz32(bit)] = ROWS - y;
      fresh ^= bit;
    }
    covered |= row;
  }
  for (let x = 0; x < COLS; x++) { total += h[x]; if (x) bump += Math.abs(h[x] - h[x - 1]); }
  let score = -c.wHeight * total + c.wLines * lines - c.wHoles * holes;
  const k4 = c.wTetris || 0, k5 = c.wPenta || 0, k = Math.max(k4, k5);
  if (k) {
    // 4行・5行消しねらい：1列だけ深い「井戸」を残すと加点、小さな消しは少し減点、4行・5行消しは大きく加点。
    // 5行消しを狙うときは井戸を5段まで深くする
    let well = 0, wx = -1;
    for (let x = 0; x < COLS; x++) {
      const d = Math.min(x ? h[x - 1] : ROWS, x < COLS - 1 ? h[x + 1] : ROWS) - h[x];
      if (d > well) { well = d; wx = x; }
    }
    if (wx >= 0) bump -= (wx ? Math.abs(h[wx] - h[wx - 1]) : 0) + (wx < COLS - 1 ? Math.abs(h[wx + 1] - h[wx]) : 0);
    score += k4 * tetrises + k5 * pentas - k * 0.2 * small + k * 0.1 * Math.min(well, k5 > k4 ? 5 : 4);
    // 下半分に積むのは許し（高さの減点をゆるめる）、半分より高くなったら強く減点して詰まりを防ぐ
    // 受け取ったせり上がり（pending）があるときは、そのぶん安全な高さを下げる
    // risk：5マスが出るルールでは形がそろいにくいので小さくし、積む高さを抑える
    const risk = c.risk ?? 1;
    const maxH = Math.max(...h), safe = Math.max(2, ROWS * (0.3 + 0.2 * risk) - (c.pending || 0));
    score += c.wHeight * total * Math.min(0.7, k * 0.12) * risk;
    if (maxH > safe) score -= (maxH - safe) ** 2 * 0.5;
  }
  return score - c.wBump * bump;
}

function* placements(b, type) {
  const top = topRow(b);
  for (const form of FORMS[type]) {
    for (let x = form.minX; x <= form.maxX; x++) {
      const res = drop(b, form, x, top);
      if (res) yield { r: form.r, x, b: res.b, cleared: res.cleared };
    }
  }
}

// queue[0] が今のブロック、queue[1..] が次以降。
// 先読みはビームサーチ：各手で評価の高い候補を width 個だけ残して、depth 手先まで進める
export function bestMove(board, queue, c) {
  prepare();
  const bits = board instanceof Uint16Array ? board : toBits(board);
  const depth = Math.min(c.depth | 0, queue.length - 1);
  const width = Math.max(1, c.width | 0);
  let beam = [];
  for (const p of placements(bits, queue[0])) {
    const tet = p.cleared === 4 ? 1 : 0, pen = p.cleared >= 5 ? 1 : 0;
    const small = tet || pen ? 0 : p.cleared;
    beam.push({ root: p, b: p.b, lines: p.cleared, tet, pen, small, s: evaluate(p.b, p.cleared, c, tet, pen, small) });
  }
  if (!beam.length) return null;

  for (let d = 1; d <= depth; d++) {
    beam.sort((a, b) => b.s - a.s);
    const next = [];
    for (const n of beam.slice(0, width)) {
      for (const q of placements(n.b, queue[d])) {
        const lines = n.lines + q.cleared, tet = n.tet + (q.cleared === 4 ? 1 : 0), pen = n.pen + (q.cleared >= 5 && d <= SOON ? 1 : 0);
        // 5行消しの加点も近い先だけ（遠い先の5行消しを夢見て高く積み、詰まるのを防ぐ）
        // 小さな消しの減点は近い先（SOON 手まで）だけ数える。先読みが深いと減点が積み重なり、消すのを避けて詰まるため
        const small = n.small + (d <= SOON && q.cleared < 4 ? q.cleared : 0);
        next.push({ root: n.root, b: q.b, lines, tet, pen, small, s: evaluate(q.b, lines, c, tet, pen, small) });
      }
    }
    if (!next.length) break;           // 先で詰むなら、そこまでの結果で決める
    beam = next;
  }

  // 最初の置き方ごとに一番良い結果を集め、ぶれを足して選ぶ
  const byRoot = new Map();
  for (const n of beam) if (!byRoot.has(n.root) || n.s > byRoot.get(n.root)) byRoot.set(n.root, n.s);
  let best = null;
  for (const [root, score] of byRoot) {
    const s = score + (Math.random() - 0.5) * c.noise;
    if (!best || s > best.s) best = { r: root.r, x: root.x, s };
  }
  return best;
}

// 1手ぶんの判断：置き場所と、HOLDしたほうが良いか。ワーカーでも画面側でも同じ関数を使う
export function decide({ bits, queue, alt, cfg, cols, rows }) {
  if (cols && (cols !== COLS || rows !== ROWS)) setSize(cols, rows);   // ワーカー側の盤面の大きさを合わせる
  const plan = bestMove(bits, queue, cfg);
  if (alt) {
    const other = bestMove(bits, alt, cfg);
    if (other && (!plan || other.s > plan.s)) return { plan, hold: true };
  }
  return { plan, hold: false };
}

// AIごとに専用のワーカーを用意する（使えない環境では null を返し、画面側で考える）
export function createWorker() {
  try {
    return new Worker(new URL('./aiworker.js', import.meta.url), { type: 'module' });
  } catch (e) {
    return null;
  }
}

// 決めた場所まで、人間と同じ操作（HOLD→回転→横移動→落下）で動かす。
// cfg は参照で持つので、プレイ中に設定を変えてもすぐ反映される
export class AIController {
  constructor(game, cfg, worker = null) {
    this.game = game;
    this.cfg = cfg;
    this.worker = worker;
    this.forId = -1;        // 置き場所を決め終えたブロック
    this.asked = -1;        // ワーカーに問い合わせ中のブロック
    this.askedAt = 0;
    this.plan = null;
    this.t = 0;
    this.steps = 0;
    this.waitSince = 0;     // 画面側で考える場合の順番待ち（公平に回すため）
    if (worker) {
      worker.onmessage = e => this.receive(e.data.id, e.data.res);
      worker.onerror = () => { this.worker = null; this.asked = -1; };   // 失敗したら画面側で考える
    }
  }

  get needsPlan() { return !this.game.over && this.forId !== this.game.pieceId && this.asked !== this.game.pieceId; }

  request() {
    const g = this.game, c = this.cfg, bits = toBits(g.board);
    let alt = null;
    if (c.useHold && g.holdCount && g.canHold) {
      const h = g.holdPreview();
      if (h.type) alt = [h.type, ...h.rest];
    }
    // 5マスだけのときは形がそろいにくく、4行消しを狙うと詰まりやすいので狙わない
    const wTetris = g.pieces === 'pento' ? 0 : c.wTetris;
    // 5行消しは、5マスの棒（I5）がもうすぐ来るとき（先読みの範囲か HOLD にあるとき）だけ狙う
    const soon = [g.piece.type, ...g.queue.slice(0, Math.min(c.depth | 0, SOON) + 2), ...g.holds].includes('I5');
    const wPenta = g.pieces !== 'tetro' && soon ? c.wPenta : 0;
    const risk = { tetro: 1, mix: 0.6, pento: 0 }[g.pieces] ?? 1;   // 5マスだけのときは高く積むのを許さない
    return { bits, queue: [g.piece.type, ...g.queue], alt, cfg: { ...c, pending: g.pending, wTetris, wPenta, risk }, cols: COLS, rows: ROWS };
  }

  // 判断の結果を受け取る。考えている間にブロックが変わっていたら捨てる
  receive(id, res) {
    const g = this.game;
    if (this.asked === id) this.asked = -1;
    if (g.over || id !== g.pieceId) return;
    if (res.hold && g.canHold) { g.hold(); return; }   // HOLDして、次のブロックで考え直す
    this.forId = id;
    this.plan = res.plan;
    this.steps = 0;
    // 考えるのにかかった時間は「考える時間」に含める
    this.t = this.cfg.step - this.cfg.think + (performance.now() - this.askedAt);
  }

  // canThink=false（画面側で考える場合の順番待ち）のときは、次のフレームに回す
  update(dt, canThink = true) {
    const g = this.game, c = this.cfg;
    if (g.over) return;
    if (this.forId !== g.pieceId) {
      if (this.asked === g.pieceId) return;           // ワーカーの返事待ち
      const id = g.pieceId;
      this.askedAt = performance.now();
      if (this.worker) {
        this.asked = id;
        this.worker.postMessage({ id, req: this.request() });
        return;
      }
      if (!canThink) { if (!this.waitSince) this.waitSince = this.askedAt; return; }
      this.waitSince = 0;
      this.receive(id, decide(this.request()));
      if (this.forId !== g.pieceId) return;
      this.t -= dt;
    }
    this.t += dt;
    if (c.step <= 0) {
      // 0ms：考える時間が過ぎたら、そのフレームのうちに置き終える
      if (this.t < 0) return;
      for (let i = 0; i < 100 && this.forId === g.pieceId && !g.over; i++) this.step();
      return;
    }
    while (this.t >= c.step && this.forId === g.pieceId && !g.over) {
      this.t -= c.step;
      this.step();
    }
  }

  stop() { this.worker?.terminate(); this.worker = null; }

  step() {
    const g = this.game, p = g.piece, plan = this.plan;
    this.steps++;
    if (!plan || this.steps > 80) return g.hardDrop();
    if (p.rot !== plan.r) { if (!g.rotate()) plan.r = p.rot; return; }
    if (p.x < plan.x) { if (!g.move(1)) plan.x = p.x; return; }
    if (p.x > plan.x) { if (!g.move(-1)) plan.x = p.x; return; }
    if (this.cfg.drop) g.hardDrop(); else g.softDrop();
  }
}
