// ゲームのルールだけを扱う（画面や入力には関わらない）
// 盤面の大きさ。setSize で変えられる（ほかのファイルからも常に最新の値が見える）
export let COLS = 10, ROWS = 20;
export const SIZE_LIMITS = { cols: [4, 16], rows: [8, 40] };   // 幅は16まで（AIが1行を16ビットで扱うため）
export function setSize(cols, rows) {
  COLS = Math.max(SIZE_LIMITS.cols[0], Math.min(SIZE_LIMITS.cols[1], cols | 0));
  ROWS = Math.max(SIZE_LIMITS.rows[0], Math.min(SIZE_LIMITS.rows[1], rows | 0));
}

// ブロックの形はデータで定義（左上を原点にした座標）
// 4マス（テトロミノ）7種
export const TETRO = ['I', 'O', 'T', 'S', 'Z', 'J', 'L'];
export const SHAPES = {
  I: [[0, 1], [1, 1], [2, 1], [3, 1]],
  O: [[1, 0], [2, 0], [1, 1], [2, 1]],
  T: [[1, 0], [0, 1], [1, 1], [2, 1]],
  S: [[1, 0], [2, 0], [0, 1], [1, 1]],
  Z: [[0, 0], [1, 0], [1, 1], [2, 1]],
  J: [[0, 0], [0, 1], [1, 1], [2, 1]],
  L: [[2, 0], [0, 1], [1, 1], [2, 1]],
  // 5マス（ペントミノ）18種。回転だけでは重ならない鏡写しの形（○m）も入れている
  F:   [[1, 0], [2, 0], [0, 1], [1, 1], [1, 2]],
  Fm:  [[0, 0], [1, 0], [1, 1], [2, 1], [1, 2]],
  I5:  [[0, 2], [1, 2], [2, 2], [3, 2], [4, 2]],
  L5:  [[3, 0], [0, 1], [1, 1], [2, 1], [3, 1]],
  J5:  [[0, 0], [0, 1], [1, 1], [2, 1], [3, 1]],
  N5:  [[0, 0], [1, 0], [1, 1], [2, 1], [3, 1]],
  N5m: [[2, 0], [3, 0], [0, 1], [1, 1], [2, 1]],
  P:   [[0, 0], [1, 0], [0, 1], [1, 1], [0, 2]],
  Pm:  [[0, 0], [1, 0], [0, 1], [1, 1], [1, 2]],
  T5:  [[0, 0], [1, 0], [2, 0], [1, 1], [1, 2]],
  U:   [[0, 0], [2, 0], [0, 1], [1, 1], [2, 1]],
  V:   [[0, 0], [0, 1], [0, 2], [1, 2], [2, 2]],
  W:   [[0, 0], [0, 1], [1, 1], [1, 2], [2, 2]],
  X:   [[1, 0], [0, 1], [1, 1], [2, 1], [1, 2]],
  Y:   [[1, 0], [0, 1], [1, 1], [2, 1], [3, 1]],
  Ym:  [[2, 0], [0, 1], [1, 1], [2, 1], [3, 1]],
  Z5:  [[0, 0], [1, 0], [1, 1], [1, 2], [2, 2]],
  S5:  [[1, 0], [2, 0], [1, 1], [0, 2], [1, 2]],
};
export const TYPES = Object.keys(SHAPES);
export const PENTO = TYPES.filter(t => !TETRO.includes(t));

// 5マスのブロックの色は、テーマにある7色から借りる
const BASE_COLOR = {
  F: 'T', Fm: 'L', I5: 'I', L5: 'L', J5: 'J', N5: 'S', N5m: 'Z', P: 'O', Pm: 'O',
  T5: 'T', U: 'J', V: 'L', W: 'S', X: 'Z', Y: 'I', Ym: 'T', Z5: 'Z', S5: 'S',
};
export const colorKey = type => BASE_COLOR[type] || type;

// 回転の基準にする四角の大きさ（形が入る正方形の一辺）
const BOX = Object.fromEntries(TYPES.map(t => [t, Math.max(...SHAPES[t].flat()) + 1]));

// 出てくるブロックの組み合わせ
export const PIECE_SETS = {
  tetro: { name: '4マスだけ' },
  mix:   { name: '4＋5マス' },
  pento: { name: '5マスだけ' },
};

const POINTS = [0, 100, 300, 500, 800, 1200];   // 消したライン数ごとの得点（5行は5マスの棒で消せる）
export const ATTACK = [0, 0, 1, 2, 4, 6];    // 消したライン数ごとに相手へ送るせり上がり段数
const LOCK_DELAY = 450;                   // 着地してから固定されるまでのミリ秒
const MAX_RESETS = 15;                    // 着地後に動かして固定を延ばせる回数
const GARBAGE = 'G';
const QUEUE = 17;                        // 先の分まで用意しておくブロック数（AIの先読み16手＋HOLD用）                      // せり上がりブロックの印

export const emptyBoard = () => Array.from({ length: ROWS }, () => Array(COLS).fill(null));

export function rotateCells(cells, type) {
  if (type === 'O') return cells;
  const n = BOX[type];                     // 時計回り: (x, y) → (n-1-y, x)
  return cells.map(([x, y]) => [n - 1 - y, x]);
}

export function collides(board, cells, x, y) {
  return cells.some(([cx, cy]) => {
    const px = x + cx, py = y + cy;
    return px < 0 || px >= COLS || py >= ROWS || (py >= 0 && board[py][px] !== null);
  });
}

export function dropY(board, cells, x, y) {
  while (!collides(board, cells, x, y + 1)) y++;
  return y;
}

// 盤面にブロックを置いた新しい盤面を返す（はみ出したら null）
export function place(board, cells, x, y, type) {
  const b = board.map(r => r.slice());
  for (const [cx, cy] of cells) {
    const py = y + cy;
    if (py < 0) return null;
    b[py][x + cx] = type;
  }
  return b;
}

export function clearLines(board) {
  const kept = board.filter(r => r.some(c => c === null));
  const cleared = ROWS - kept.length;
  while (kept.length < ROWS) kept.unshift(Array(COLS).fill(null));
  return { board: kept, cleared };
}

export class Game {
  // holdCount: HOLD の枠の数（0 なら HOLD なし）
  // garbageDelay: 受け取ったおじゃまがせり上がれるようになるまでの時間(ms)
  // comboRate: 連続消去のおじゃまボーナス倍率（追加段数 = 切り捨て(倍率 ×（連続回数 − 1)））
  // pieces: 出てくるブロックの組み合わせ（PIECE_SETS のキー）
  // pentoRatio: 「4マス＋5マス」のときの5マスの割合（0〜1）
  constructor({ holdCount = 0, garbageDelay = 0, comboRate = 0, pieces = 'tetro', pentoRatio = 0.5 } = {}) {
    this.pieces = PIECE_SETS[pieces] ? pieces : 'tetro';
    this.pentoRatio = Math.max(0, Math.min(1, pentoRatio));
    this.holdCount = holdCount;
    this.garbageDelay = garbageDelay;
    this.comboRate = comboRate;
    this.onAttack = null;   // (段数) => void  相手に送るとき
    this.onClear = null;    // (ライン数) => void
    this.onLock = null;     // ({cells, rows, colors, cleared, hard}) => void  演出用
    this.onGarbage = null;  // (段数) => void  せり上がったとき
    this.onLevel = null;    // (レベル) => void
    this.reset();
  }

  reset() {
    this.board = emptyBoard();
    this.bag = [];
    this.queue = [];
    this.score = 0;
    this.lines = 0;
    this.level = 1;
    this.incoming = [];     // 受け取って、まだせり上がっていないおじゃま [{ n, at }]（at: せり上がれる時刻）
    this.clock = 0;         // このゲームの経過時間(ms)
    this.over = false;
    this.pieceId = 0;
    this.combo = 0;         // 続けて消した回数（消せなかったら0に戻る）
    this.maxCombo = 0;
    this.placed = 0;        // 置いたブロックの数
    this.clearCounts = [0, 0, 0, 0, 0, 0];   // 1〜5行消しをそれぞれ何回したか（成績用）
    this.holds = Array(this.holdCount).fill(null);
    this.canHold = true;
    this.spawn();
  }

  // 1セットずつ、順番をシャッフルして出す。
  // 4マス：7種　5マス：18種
  // 混ぜる：20個のうち（割合は5%きざみなのでぴったり割り切れる）、割合ぶんを5マス、残りを4マスにする（どちらも同じ形がかたよらないよう、種類を一巡ずつ使う）
  takeFromBag() {
    if (!this.bag.length) {
      const shuffled = list => [...list].sort(() => Math.random() - 0.5);
      if (this.pieces === 'pento') this.bag = shuffled(PENTO);
      else if (this.pieces === 'mix') {
        const p = Math.round(20 * this.pentoRatio);
        const pentos = [...shuffled(PENTO), ...shuffled(PENTO)].slice(0, p);
        const tetros = [...shuffled(TETRO), ...shuffled(TETRO), ...shuffled(TETRO)].slice(0, 20 - p);
        this.bag = shuffled([...pentos, ...tetros]);
      } else this.bag = [...TETRO];
      for (let i = this.bag.length - 1; i > 0; i--) {
        const j = Math.floor(Math.random() * (i + 1));
        [this.bag[i], this.bag[j]] = [this.bag[j], this.bag[i]];
      }
    }
    return this.bag.pop();
  }

  spawn(fromHold = null) {
    while (this.queue.length < QUEUE + 1) this.queue.push(this.takeFromBag());
    const type = fromHold || this.queue.shift();   // 残り QUEUE 個が「次以降」
    // 盤面の中央、いちばん上の段から出す
    const cells = SHAPES[type].map(c => [...c]);
    this.piece = { type, cells, x: Math.floor((COLS - Math.max(BOX[type], 3)) / 2), y: -Math.min(...cells.map(c => c[1])), rot: 0 };
    this.pieceId++;
    this.gravityT = 0;
    this.lockT = 0;
    this.resets = 0;
    if (collides(this.board, this.piece.cells, this.piece.x, this.piece.y)) this.over = true;
  }

  get next() { return this.queue[0]; }
  get speed() { return Math.max(70, 800 - (this.level - 1) * 70); }  // 1マス落ちるまでのミリ秒

  grounded() {
    const p = this.piece;
    return collides(this.board, p.cells, p.x, p.y + 1);
  }

  ghostY() {
    const p = this.piece;
    return dropY(this.board, p.cells, p.x, p.y);
  }

  touched() {
    if (this.resets < MAX_RESETS) { this.lockT = 0; this.resets++; }
  }

  move(dx) {
    const p = this.piece;
    if (this.over || collides(this.board, p.cells, p.x + dx, p.y)) return false;
    p.x += dx;
    this.touched();
    return true;
  }

  rotate() {
    const p = this.piece;
    if (this.over) return false;
    const r = rotateCells(p.cells, p.type);
    for (const [kx, ky] of [[0, 0], [-1, 0], [1, 0], [-2, 0], [2, 0], [0, -1]]) {  // 壁際でもずらして回す
      if (!collides(this.board, r, p.x + kx, p.y + ky)) {
        p.cells = r; p.x += kx; p.y += ky;
        p.rot = (p.rot + 1) % 4;
        this.touched();
        return true;
      }
    }
    return false;
  }

  softDrop() {
    if (this.over) return;
    if (this.grounded()) return this.lock();
    this.piece.y++;
    this.score += 1;
    this.gravityT = 0;
  }

  hardDrop() {
    if (this.over) return;
    const y = this.ghostY();
    this.score += (y - this.piece.y) * 2;
    this.piece.y = y;
    this.lock(true);
  }

  // まだせり上がっていないおじゃまの合計と、そのうちもうせり上がれる段数
  get pending() { return this.incoming.reduce((a, g) => a + g.n, 0); }
  get pendingReady() { return this.incoming.reduce((a, g) => a + (g.at <= this.clock ? g.n : 0), 0); }

  update(dt) {
    if (this.over) return;
    this.clock += dt;
    if (this.grounded()) {
      this.lockT += dt;
      if (this.lockT >= LOCK_DELAY) this.lock();
      return;
    }
    this.lockT = 0;
    this.gravityT += dt;
    while (this.gravityT >= this.speed && !this.grounded()) {
      this.gravityT -= this.speed;
      this.piece.y++;
    }
  }

  lock(hard = false) {
    const p = this.piece;
    const placed = place(this.board, p.cells, p.x, p.y, p.type);
    if (!placed) { this.over = true; return; }
    const rows = [];
    placed.forEach((r, y) => { if (r.every(c => c !== null)) rows.push(y); });
    const colors = Object.fromEntries(rows.map(y => [y, placed[y].slice()]));
    const { board, cleared } = clearLines(placed);
    this.board = board;
    this.placed++;
    if (cleared) this.clearCounts[Math.min(cleared, 5)]++;
    this.combo = cleared ? this.combo + 1 : 0;
    this.maxCombo = Math.max(this.maxCombo, this.combo);
    this.onLock?.({ cells: p.cells.map(([cx, cy]) => [p.x + cx, p.y + cy]), rows, colors, cleared, hard, combo: this.combo });

    if (cleared) {
      this.lines += cleared;
      this.score += POINTS[cleared] * this.level;
      const before = this.level;
      this.level = Math.floor(this.lines / 10) + 1;
      if (this.level > before) this.onLevel?.(this.level);
      this.onClear?.(cleared);
    }

    // 攻撃：消した行数の段数＋連続ボーナス。まず自分に溜まったおじゃまを古い順に打ち消し、残りを相手へ
    let attack = cleared ? ATTACK[cleared] + Math.floor(this.comboRate * (this.combo - 1) + 1e-9) : 0;
    while (attack > 0 && this.incoming.length) {
      const g = this.incoming[0], k = Math.min(attack, g.n);
      g.n -= k;
      attack -= k;
      if (!g.n) this.incoming.shift();
    }
    if (attack > 0) this.onAttack?.(attack);

    if (!cleared && this.pendingReady > 0) this.applyGarbage();
    this.canHold = true;
    if (!this.over) this.spawn();
  }

  // HOLD：今のブロックを枠にしまう。slot を指定するとその枠と入れ替える。
  // 指定がなければ空いた枠へ。全部埋まっていれば一番古い枠と入れ替える。1つのブロックにつき1回まで
  hold(slot = -1) {
    if (this.over || !this.holdCount || !this.canHold) return false;
    const cur = this.piece.type;
    let out;
    if (slot >= 0 && slot < this.holdCount) {
      out = this.holds[slot];
      this.holds[slot] = cur;
    } else {
      const empty = this.holds.indexOf(null);
      if (empty >= 0) { this.holds[empty] = cur; out = null; }
      else { out = this.holds.shift(); this.holds.push(cur); }
    }
    this.spawn(out);
    this.canHold = false;
    return true;
  }

  // HOLD したら次に出てくるブロック（AIが比べるため）
  holdPreview() {
    const empty = this.holds.indexOf(null);
    return empty >= 0 ? { type: this.queue[0], rest: this.queue.slice(1) } : { type: this.holds[0], rest: this.queue };
  }

  receive(n) {
    n = Math.min(n, ROWS - this.pending);
    if (n > 0) this.incoming.push({ n, at: this.clock + this.garbageDelay });
  }

  applyGarbage() {
    // せり上がれるものだけ、古い順に一度に8段まで
    let n = 0;
    while (n < 8 && this.incoming.length && this.incoming[0].at <= this.clock) {
      const g = this.incoming[0], k = Math.min(8 - n, g.n);
      g.n -= k;
      n += k;
      if (!g.n) this.incoming.shift();
    }
    const hole = Math.floor(Math.random() * COLS);
    for (let i = 0; i < n; i++) {
      const top = this.board.shift();
      if (top.some(c => c !== null)) this.over = true;
      const row = Array(COLS).fill(GARBAGE);
      row[hole] = null;
      this.board.push(row);
    }
    this.onGarbage?.(n);
  }
}
