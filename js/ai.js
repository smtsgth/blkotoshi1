// CPUの設定（調整画面の表とプリセット）と、決めた場所まで動かす操作。
// 置き場所を考える中身は PureScript（src/Blk/AI.purs）にある
import { COLS, ROWS } from './engine.js';
import * as PS from '../output/Blk.AI/index.js';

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
const SOON = PS.soon;   // 5行消しを狙うのは、5マスの棒がこの手数以内に来るときだけ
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

// ===== 考える部分 =====
// 置き場所を探す（ビット盤面のビームサーチ）のは PureScript（src/Blk/AI.purs）。
// ここでは、ワーカーでも画面側でも同じ形で呼べるようにするだけ
export function decide(req) {
  return PS.decide(req)();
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
    const g = this.game, c = this.cfg, bits = PS.toBits(g.s.board);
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
    // PureScript 側に渡すので、整数は整数に、使わない値も含めて形をそろえる
    const cfg = {
      wHeight: c.wHeight, wLines: c.wLines, wHoles: c.wHoles, wBump: c.wBump, noise: c.noise,
      depth: c.depth | 0, width: c.width | 0, pending: g.pending, wTetris, wPenta, risk,
    };
    return { bits, queue: [g.piece.type, ...g.queue], alt, cfg, cols: COLS, rows: ROWS };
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
