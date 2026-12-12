// 全体のつなぎ役：メニュー、ゲーム進行、プレイヤー間の攻撃、順位
import { Game, COLS, ROWS, setSize, PIECE_SETS } from './engine.js';
import { AIController, PARAMS, PRESETS, makeConfig, presetOf, createWorker } from './ai.js';
import { THEMES } from './themes.js';
import { sizeCanvas, drawBoard, drawSample, drawSample5, drawSide, sideUnits, sideWidth, holdSlotAt, setPentoColors, setPentoSkin } from './render.js';
import { SKINS } from './skins.js';
import { Effects, FX_OPTIONS, ATTACK_SHAKE, defaultFx } from './effects.js';
import { Sound, SFX, TRACKS } from './sound.js';
import { AttackFx, STYLES as ATTACK_STYLES } from './attackfx.js';
import { bindControls } from './input.js';
import { Stats, MODES, modeLabel, fmtTime } from './stats.js';
import { BACKGROUNDS, applyBackground } from './backgrounds.js';

const $ = id => document.getElementById(id);
const MAX_PLAYERS = 4;
const AI_BUDGET = 8;        // 1フレームでAIが考えてよい時間(ms)。超えたら次のフレームに回す
const RUSH_START = 90000;   // 対戦開始から、全員にせり上がりが始まるまで(ms)
const RUSH_EVERY = 5000;    // せり上がりの間隔(ms)
const GAP = 10, TAG_H = 102;   // 盤面の上の名前欄（3行）の高さ＋すき間  // TAG_H: 小さい盤面の上の名前欄（高さ30＋すき間6）

// 端末に保存（使えない環境でも動くように）
const store = {
  get(k, d) { try { const v = localStorage.getItem('blk-' + k); return v === null ? d : JSON.parse(v); } catch (e) { return d; } },
  set(k, v) { try { localStorage.setItem('blk-' + k, JSON.stringify(v)); } catch (e) { /* 保存できなくても続行 */ } },
};

// AI設定は4人分を持つ（P1がAIのときは0番を使う）
function loadAIs() {
  const saved = store.get('ais', []);
  return Array.from({ length: MAX_PLAYERS }, (_, i) => {
    const { look, ...old } = saved[i] || {};          // 旧版の「先読みオン・オフ」を手数に置き換える
    const cfg = { ...makeConfig('normal'), ...old };
    if (look !== undefined && old.depth === undefined) cfg.depth = look ? 1 : 0;
    // 後から増えた項目（4行・5行消しの加点）が無い古い設定は、元のプリセットに合わせた値を入れる（プリセット表示を保つため）
    const added = ['wTetris', 'wPenta'].filter(key => old[key] === undefined);
    if (added.length) {
      const k = Object.keys(PRESETS).find(key => PARAMS.every(p => added.includes(p.key) || PRESETS[key][p.key] === cfg[p.key]));
      for (const key of added) cfg[key] = k ? PRESETS[k][key] : 0;
    }
    return cfg;
  });
}
const settings = {
  count: store.get('count', 2),
  mode: store.get('mode', 'endless'),    // 1人のときのモード（MODES のキー）
  sprintLines: store.get('sprintLines', MODES.sprint.def),   // 何ライン消すまでのタイムか
  ultraMin: store.get('ultraMin', MODES.ultra.def),          // 何分間の得点か
  next: store.get('next', 1),            // 次のブロックの表示数 0〜6
  hold: store.get('hold', 1),            // HOLD の枠の数 0〜5
  pieces: store.get('pieces', 'tetro'),  // 出てくるブロック：4マスだけ／4マス＋5マス／5マスだけ
  pentoRatio: store.get('pentoRatio', 50),  // 4マス＋5マスのときの5マスの割合（%）
  pentoColor: store.get('pentoColor', true),   // 5マスに専用の色を使うか
  skin5: store.get('skin5', 'retro'),           // 5マスのブロックの見た目（4マスとは別に選べる）
  garbageDelay: store.get('garbageDelay', 0),   // おじゃまの遅れ(ms)
  comboRate: store.get('comboRate', 0.5),       // 連続消去のおじゃま倍率
  cols: store.get('cols', 10),           // 盤面の幅
  rows: store.get('rows', 20),           // 盤面の高さ
  p1: store.get('p1', 'human'),          // 'human' | 'ai'
  theme: store.get('theme', 'soda'),
  bg: store.get('bg', 'plain'),          // 背景の模様（BACKGROUNDS の id）
  skin: store.get('skin', 'gloss'),
  fx: { ...defaultFx(), ...store.get('fx', {}) },
  attackFx: store.get('attackFx', 'orb'),   // おじゃまを送ったときの演出
  sound: { sfx: 0.7, bgm: 0.4, soft: 0.6, track: 'soyokaze', ...store.get('sound', {}) },   // soft：効果音のやわらかさ 0〜1
  ais: loadAIs(),
};
// 古い保存データや、表に無い値になっていたら初期値に戻す
if (!MODES[settings.mode]) settings.mode = 'endless';
if (!MODES.sprint.targets.includes(settings.sprintLines)) settings.sprintLines = MODES.sprint.def;
if (!MODES.ultra.targets.includes(settings.ultraMin)) settings.ultraMin = MODES.ultra.def;
const saveAIs = () => store.set('ais', settings.ais);
const stats = new Stats(store);
// いま選んでいる一人用モードと目標、ルール（記録を分ける単位）
const targetOf = mode => mode === 'sprint' ? settings.sprintLines : mode === 'ultra' ? settings.ultraMin : null;
const ruleNow = () => ({ cols: settings.pieces === 'tetro' ? settings.cols : Math.max(5, settings.cols), rows: settings.rows, pieces: settings.pieces, pentoRatio: settings.pentoRatio });

let theme = THEMES[0];
const sound = new Sound(settings.sound);
const sfx = name => sound.play(name);
const attackFx = new AttackFx($('fxLayer'));
const skin = () => SKINS.find(k => k.id === settings.skin) || SKINS[0];
const applySkin5 = () => setPentoSkin(SKINS.find(k => k.id === settings.skin5) || null);
let players = [];       // { i, game, ai, human, rank }
let views = [];         // { cv, ctx, cell } 盤面ごとのキャンバス
let running = false, paused = false, last = 0, editing = 0;
let elapsed = 0, rushT = 0;   // 対戦の経過時間と、せり上がりラッシュの間隔計測
let match = null;             // いまのゲームの決まりごと { n, mode, target, rule }（mode は1人のときだけ。対戦は 'vs'）
let playTime = 0;             // いまのゲームの経過時間(ms)。一時停止中は進まない

const aiLabel = i => { const k = presetOf(settings.ais[i]); return k ? PRESETS[k].name : 'カスタム'; };
const shownCount = () => (running || paused) && players.length ? players.length : settings.count;
const isHumanSlot = i => i === 0 && settings.p1 === 'human';
function nameOf(i) {
  const human = players[i] ? players[i].human : isHumanSlot(i);
  return human ? 'あなた' : `P${i + 1}`;
}

// ===== テーマ =====
function applyTheme(id) {
  theme = THEMES.find(t => t.id === id) || THEMES[0];
  settings.theme = theme.id;
  store.set('theme', theme.id);
  const s = document.documentElement.style;
  for (const k of ['bg', 'panel', 'board', 'ink', 'dim', 'acc', 'btn']) s.setProperty('--' + k, theme[k]);
  document.querySelector('meta[name=theme-color]').content = theme.bg;
  renderMenu();
  draw();
}

// ===== レイアウト =====
// 人が操作するとき：P1を大きく、ほかは右に縦並び
// 全員AIのとき　：全員を同じ大きさで並べる（列数は一番大きく映る数を選ぶ）
const NUM = new Intl.NumberFormat('ja-JP');
const fmtNum = n => NUM.format(n);
const hasHuman = () => ((running || paused) && players.length ? players[0].human : settings.p1 === 'human');
let zoomIdx = null, zoomViews = [];   // 拡大表示：いま見ている盤面と、各盤面のキャンバス

function buildPanes(n) {
  if (views.length === n) return;
  document.querySelectorAll('.pane.extra').forEach(e => e.remove());
  $('arena').insertAdjacentHTML('beforeend', Array.from({ length: n - 1 }, (_, k) => `
    <section class="pane extra" data-i="${k + 1}">
      <div class="tag"><div class="nm"><span class="who" id="who${k + 1}"></span><span class="lvb" id="lv${k + 1}"></span></div><span class="sub" id="sub${k + 1}"></span></div>
      <div class="brow"><canvas id="cv${k + 1}" aria-label="P${k + 2}の盤面"></canvas><canvas id="side${k + 1}" class="side" hidden></canvas></div>
      <div class="callout" id="co${k + 1}" aria-live="polite"></div>
    </section>`).join(''));
  views = Array.from({ length: n }, (_, i) => ({ cv: $(i ? 'cv' + i : 'p1'), side: $('side' + i) }));
}

// 盤面の並べ方：全員を1画面に収める（スクロールしない）
// 人が操作するとき：P1 を大きく、ほかは右に縦並び か 下に横並び（P1 が大きくなるほう）
// 全員AIのとき　：全員を同じ大きさで、いちばん大きく映る列の数で並べる
// 小さな盤面の名前欄は、文字を小さくした「mini」にして場所をとらないようにする
function layout() {
  const n = shownCount();
  buildPanes(n);
  const human = hasHuman();
  document.body.classList.toggle('watch', !human);
  document.body.classList.toggle('multi', n > 1);
  const vm = viewMode();
  $('subtitle').textContent = !human ? 'AI観戦中・盤面をタップで拡大' : n > 1 ? '相手の盤面をタップで拡大' : modeLabel(vm.mode, vm.target);
  const arena = $('arena');
  const W = arena.clientWidth - 24, H = arena.clientHeight - 20;   // 余白と枠線のぶんを引く
  const units = sideUnits(settings.next, holdCount());
  const f = units ? sideRatio(units) : 0, sg = units ? 6 : 0;
  // 横に広く縦が短い画面（スマホの横向きなど）では、名前欄を盤面の左に置いて、縦を盤面に使う
  const wide = W > H * 1.15;
  document.body.classList.toggle('wide', wide);

  // どの盤面を小さな名前欄にするか決めてから、名前欄の実際の大きさを測る（文字の大きさの設定で変わるため）
  const panes = views.map(v => v.cv.closest('.pane'));
  const mini = i => n > 1 && (human ? i > 0 : n >= 3);
  panes.forEach((p, i) => p.classList.toggle('mini', mini(i)));
  const measure = p => {
    const t = p.querySelector('.tag');
    return wide ? { th: 0, tw: t.offsetWidth + 10 } : { th: t.offsetHeight + 6, tw: 0 };
  };
  views.forEach((v, i) => setTag(i, $('who' + i), $('sub' + i), false, $('lv' + i)));   // 中身を入れてから測る
  const big = measure(panes[0]), small = n > 1 ? measure(panes[1]) : big;
  const tagOf = i => (mini(i) ? small : big);

  // 盤面＋HOLD・NEXT＋名前欄が w×h に入る1マスの大きさ、と、その大きさのときの幅・高さ
  const fitIn = (w, h, t) => Math.max(2, Math.min((h - t.th) / ROWS, (w - sg - t.tw) / (COLS + f)));
  const paneW = (c, t) => c * (COLS + f) + sg + t.tw;
  const paneH = (c, t) => c * ROWS + t.th;

  const cells = [];
  let plan = { cols: 1 };
  if (n === 1) {
    cells.push(fitIn(W, H, big));
  } else if (human) {
    // ほかの盤面の大きさを P1 の k 倍として、k を変えながら一番よい並べ方を探す（P1 を優先、ほかも見やすく）
    const m = n - 1, L = COLS + f;
    let best = null;
    for (let k = 0.3; k <= 0.701; k += 0.05) {
      // 案A：右に縦並び
      const cA = Math.min(
        (W - 2 * sg - big.tw - small.tw - GAP) / ((1 + k) * L),
        (H - big.th) / ROWS,
        ((H - (m - 1) * GAP) / m - small.th) / (k * ROWS));
      // 案B：下に横並び
      const cB = Math.min(
        (W - big.tw - sg) / L,
        ((W - (m - 1) * GAP) / m - small.tw - sg) / (k * L),
        (H - big.th - small.th - GAP) / ((1 + k) * ROWS));
      for (const [kind, c] of [['side', cA], ['below', cB]]) {
        const score = c * (1 + 1.2 * k);      // P1 の大きさを主に、ほかの盤面も見える大きさになるよう評価する
        if (c > 0 && (!best || score > best.score)) best = { kind, c, s: c * k, score };
      }
    }
    plan = { kind: best.kind, m };
    cells.push(best.c);
    while (cells.length < n) cells.push(best.s);
  } else {
    // 全員AI：列の数を1〜n で試し、いちばん大きく映るものを選ぶ
    let best = { s: 0, cols: 1 };
    for (let cols = 1; cols <= n; cols++) {
      const rows = Math.ceil(n / cols);
      const sz = fitIn((W - (cols - 1) * GAP) / cols, (H - (rows - 1) * GAP) / rows, small);
      if (sz > best.s) best = { s: sz, cols };
    }
    plan = { cols: best.cols };
    while (cells.length < n) cells.push(best.s);
  }

  const main = panes[0];
  if (plan.kind === 'side') {
    arena.style.gridTemplateColumns = 'auto auto';
    main.style.gridColumn = '1';
    main.style.gridRow = `1 / span ${plan.m}`;
    panes.slice(1).forEach(p => { p.style.gridColumn = '2'; });
  } else if (plan.kind === 'below') {
    arena.style.gridTemplateColumns = `repeat(${plan.m}, auto)`;
    main.style.gridColumn = '1 / -1';
    main.style.gridRow = '';
    panes.slice(1).forEach(p => { p.style.gridColumn = ''; });
  } else {
    arena.style.gridTemplateColumns = `repeat(${plan.cols}, auto)`;
    main.style.gridColumn = main.style.gridRow = '';
    panes.slice(1).forEach(p => { p.style.gridColumn = ''; });
  }

  views.forEach((v, i) => {
    v.cell = Math.max(2, Math.floor(cells[i]));   // 画面に入る大きさを優先
    v.ctx = sizeCanvas(v.cv, COLS * v.cell, ROWS * v.cell);
    v.side.hidden = !units;
    v.u = units ? v.cell * f / 4.6 : 0;
    v.sctx = units ? sizeCanvas(v.side, sideWidth(v.u), units * v.u + 2) : null;
    // 列の幅は「盤面＋HOLD・NEXT」に固定する（名前欄が長くても列が広がって画面からはみ出さないように）
    panes[i].style.width = wide ? '' : (COLS * v.cell + (units ? sg + sideWidth(v.u) : 0)) + 'px';
    placeCallout($('co' + i), v.cell, v.u, units);
  });
  document.querySelectorAll('[data-fit]').forEach(e => { e.textContent = ''; e._html = null; });  // 枠が変わったので文字の大きさを測り直す
  layoutZoom();
  draw();
}

// ===== 拡大表示：全員の盤面を横に並べ、左右にスクロールして切り替える =====
function buildZoom() {
  $('zpages').innerHTML = players.map((p, i) => `
    <section class="zpage" data-i="${i}">
      <div class="tag"><div class="nm"><span class="who" id="zwho${i}"></span><span class="lvb" id="zlv${i}"></span></div><span class="sub" id="zsub${i}"></span></div>
      <div class="brow"><canvas id="zcv${i}" aria-label="P${i + 1}の盤面（拡大）"></canvas><canvas id="zside${i}" class="side" hidden></canvas></div>
      <div class="callout" id="zco${i}"></div>
    </section>`).join('');
}

function layoutZoom() {
  if (zoomIdx === null) return;
  const z = $('zpages');
  const units = sideUnits(settings.next, holdCount()), f = units ? sideRatio(units) : 0;
  const W = z.clientWidth - 24, H = z.clientHeight - 104 - 16;
  const s = Math.max(8, Math.floor(Math.min(H / ROWS, (W - (units ? 6 : 0)) / (COLS + f))));
  zoomViews = players.map((p, i) => {
    const v = { cell: s, u: s * f / 4.6, ctx: sizeCanvas($('zcv' + i), COLS * s, ROWS * s) };
    const side = $('zside' + i);
    side.hidden = !units;
    v.sctx = units ? sizeCanvas(side, sideWidth(v.u), units * v.u + 2) : null;
    placeCallout($('zco' + i), s, v.u, units);
    return v;
  });
  z.scrollLeft = zoomIdx * z.clientWidth;
}

function openZoom(i) {
  if (!players[i]) return;
  zoomIdx = i;
  buildZoom();
  $('zoom').hidden = false;
  layoutZoom();
  showZoomPos();
  draw();
}

function closeZoom() {
  zoomIdx = null;
  $('zoom').hidden = true;
  zoomViews = [];
  $('zpages').innerHTML = '';
}

function showZoomPos() {
  $('zpos').textContent = `${zoomIdx + 1} / ${players.length}`;
  $('zprev').disabled = zoomIdx <= 0;
  $('znext').disabled = zoomIdx >= players.length - 1;
}

function goZoom(d) {
  const z = $('zpages'), i = Math.max(0, Math.min(players.length - 1, zoomIdx + d));
  z.scrollTo({ left: i * z.clientWidth, behavior: matchMedia('(prefers-reduced-motion: reduce)').matches ? 'auto' : 'smooth' });
}

// HOLD・NEXT の帯の幅を、盤面1マスの何倍にするか（縦に入りきるよう小さくする）
// 下に「消去」「連続」の枠（約8マスぶん）が入る場所も残す
const CALLOUT_UNITS = 8.2;
function sideRatio(units) {
  return 4.6 * Math.min(0.5, (ROWS - 0.2) / (units + CALLOUT_UNITS));
}
const holdCount = () => (players[0] ? players[0].game.holdCount : settings.hold);

// 数字が枠からはみ出すときは、入るまで文字を小さくする
function fitText(el, text, max) {
  el.dataset.fit = '1';
  if (el.textContent === text) return;
  el.textContent = text;
  let size = max;
  el.style.fontSize = size + 'px';
  while (el.scrollWidth > el.clientWidth && size > 9) el.style.fontSize = --size + 'px';
}

// 名前欄に出すモード（ゲーム中はそのゲームの決まり、始まる前はメニューで選んでいるもの）
function viewMode() {
  if (players.length && match) return match;
  return settings.count === 1 ? { mode: settings.mode, target: targetOf(settings.mode) } : { mode: 'vs' };
}

// 盤面の上の表示：1行目に名前とAIの強さ（右にレベルと落ちる速さ）、2行目に得点、3行目に行数（順位が決まったら得点の前に順位）
function setTag(i, who, sub, big = false, lvEl = null) {
  const p = players[i];
  const human = p ? p.human : isHumanSlot(i);
  const mini = !big && who.closest('.pane')?.classList.contains('mini');
  fitText(who, human ? nameOf(i) : `${nameOf(i)}・${aiLabel(i)}`, big ? 22 : mini ? 13 : 17);
  const g = p?.game;
  let html = '';
  {   // 中身は数字と決まった文字だけ（入力された文字は入らない）。始まる前は 0 を出して、名前欄の高さを変えない
    // 一人用のモードでは、ライン：タイムと残りの行数、時間：得点と残り時間
    const rank = p?.rank ? `<b class="rank">${p.rank}位</b>` : '';
    const m = viewMode();
    const score = `<div class="r">${rank}<span>得点</span><b>${fmtNum(g ? g.score : 0)}</b></div>`;
    const lines = `<div class="r"><span>行数</span><b>${fmtNum(g ? g.lines : 0)}</b></div>`;
    if (m.mode === 'sprint') {
      html = `<div class="r"><span>タイム</span><b>${fmtTime(g ? playTime : 0)}</b></div>`
           + `<div class="r"><span>行数</span><b>${fmtNum(g ? g.lines : 0)}<small>/${m.target}</small></b></div>`;
    } else if (m.mode === 'ultra') {
      html = score + `<div class="r"><span>残り</span><b>${fmtTime(m.target * 60000 - (g ? playTime : 0))}</b></div>`;
    } else html = score + lines;
  }
  fitHTML(sub, html, big ? 20 : mini ? 12 : 16);
  // 名前の行の右：レベルと、1段落ちるのにかかる時間（落ちる速さ）
  if (lvEl) {
    const lv = `Lv<b>${g ? g.level : 1}</b><small>${((g ? g.speed : 800) / 1000).toFixed(2)}秒/段</small>`;
    if (lvEl._html !== lv) { lvEl._html = lv; lvEl.innerHTML = lv; }
  }
}

function fitHTML(el, html, max) {
  el.dataset.fit = '1';
  if (el._html === html) return;
  el._html = html;
  el.innerHTML = html;
  let size = max;
  el.style.fontSize = size + 'px';
  while (el.scrollWidth > el.clientWidth && size > 10) el.style.fontSize = --size + 'px';
}

// 盤面の画面上の位置（拡大表示中は、見えている拡大した盤面）
function boardRect(i) {
  const z = zoomIdx !== null && $('zcv' + i);
  return (z || views[i].cv).getBoundingClientRect();
}

// 消した行数と連続回数：消したときだけ、盤面の右下（HOLD・NEXT と同じ列、同じ幅）に演出つきで出す。
// HOLD・NEXT が無いときは出さない
function calloutEls(i) { return [$('co' + i), $('zco' + i)].filter(Boolean); }

function callout(i, cleared, combo) {
  const html = `<div class="lbl">消去</div><div class="box${cleared >= 4 ? ' hot' : ''}"><b>×${cleared}</b></div>`
    + (combo >= 2 ? `<div class="lbl">連続</div><div class="box hot"><b>${combo}</b></div>` : '');
  for (const el of calloutEls(i)) {
    if (el.hidden) continue;
    el.innerHTML = html;
    el.classList.remove('show');
    void el.offsetWidth;            // アニメーションを最初からやり直す
    el.classList.add('show');
  }
}

function placeCallout(el, cell, u, units) {
  if (!el) return;
  const row = el.parentElement.querySelector('.brow');      // 盤面の位置を基準にする（拡大表示では中央寄せのため）
  el.hidden = !(units && row);
  if (!units || !row) return;
  el.style.setProperty('--u', u + 'px');
  el.style.left = (row.offsetLeft + COLS * cell + 6) + 'px';
  el.style.top = '';
  el.style.bottom = (el.parentElement.clientHeight - (row.offsetTop + ROWS * cell)) + 'px';   // 盤面の下端にそろえる
  el.style.width = sideWidth(u) + 'px';
}

function resetCallouts() {
  document.querySelectorAll('.callout').forEach(e => { e.innerHTML = ''; e.classList.remove('show'); });
}

// ===== 描画 =====
function draw() {
  views.forEach((v, i) => {
    if (!v.ctx) return;
    const p = players[i];
    drawBoard(v.ctx, p ? p.game : null, v.cell, theme, skin(), { ghost: !!p?.human, fx: p?.fx });
    if (v.sctx) drawSide(v.sctx, p?.game, v.u, theme, skin(), settings.next, holdCount());
    setTag(i, $('who' + i), $('sub' + i), false, $('lv' + i));
  });
  // 拡大表示は、見ている盤面と両隣だけ描く
  zoomViews.forEach((v, i) => {
    const p = players[i];
    if (!p || Math.abs(i - zoomIdx) > 1) return;
    drawBoard(v.ctx, p.game, v.cell, theme, skin(), { ghost: false, fx: p.fx });
    if (v.sctx) drawSide(v.sctx, p.game, v.u, theme, skin(), settings.next, p.game.holdCount);
    setTag(i, $('zwho' + i), $('zsub' + i), true, $('zlv' + i));
  });
}

// ===== 進行 =====
// 前のゲームのプレイヤーを片づける（AIのワーカーも止める。止めないと残り続ける）
function clearPlayers() {
  players.forEach(p => p.ai?.stop());
  players = [];
  match = null;
}

function start() {
  clearPlayers();   // 前のゲームのワーカーを止める
  // 5マスの棒（幅5）が入るよう、5マスを使うときは幅を5以上にする
  const rule = ruleNow();
  setSize(rule.cols, rule.rows);
  const n = settings.count;
  match = n === 1 ? { n, mode: settings.mode, target: targetOf(settings.mode), rule } : { n, mode: 'vs', rule };
  playTime = 0;
  players = Array.from({ length: n }, (_, i) => {
    const game = new Game({ holdCount: settings.hold, garbageDelay: settings.garbageDelay, comboRate: settings.comboRate, pieces: settings.pieces, pentoRatio: settings.pentoRatio / 100 });
    const human = isHumanSlot(i);
    const fx = new Effects(settings.fx);
    const p = { i, game, human, fx, ai: human ? null : new AIController(game, settings.ais[i], createWorker()), rank: null };
    game.onLock = info => {
      fx.onLock(info);
      if (human) sfx(info.hard ? 'hard' : 'lock');
      if (info.cleared && heard(p)) sfx('clear' + Math.min(info.cleared, 4));
      if (info.combo >= 2 && heard(p)) sound.play('combo', false, info.combo);   // 続くほど音が高くなる
    };
    game.onGarbage = n => { fx.onGarbage(n); if (heard(p)) sfx('garbage'); if (human) vibrate(40); };
    game.onLevel = () => { if (human) sfx('levelup'); };
    fx.onCallout = (cleared, combo) => callout(i, cleared, combo);
    return p;
  });
  // 攻撃は、まだ残っているほかのプレイヤーからランダムに1人へ
  for (const p of players) {
    p.game.onAttack = lines => {
      const targets = players.filter(q => q !== p && !q.game.over);
      if (!targets.length) return;
      const t = targets[Math.floor(Math.random() * targets.length)];
      t.game.receive(lines);
      if (heard(p)) sfx('attack');
      // 送った演出：送った側に「P3へ +2」、受け取る盤面へ飛ばし、届いたら受け取った側がはじける
      const style = settings.attackFx;
      if (style === 'none') return;
      if (settings.fx.text) p.fx.sent(lines, nameOf(t.i));
      attackFx.send(style, boardRect(p.i), boardRect(t.i), lines, () => t.fx.hit(lines));
    };
  }
  // 振動も消した行数で変える
  const BUZZ = [0, 15, 30, [30, 40, 30], [40, 50, 40, 50, 90]];
  if (players[0].human) players[0].game.onClear = n => vibrate(BUZZ[Math.min(n, 4)]);
  running = true;
  paused = false;
  elapsed = rushT = 0;
  closeZoom();
  attackFx.clear();
  resetCallouts();
  sfx('start');
  hideOverlay();
  $('pads').classList.toggle('off', !players[0].human);
  layout();
  last = performance.now();
  requestAnimationFrame(loop);
}

function loop(now) {
  if (!running || paused) return;
  const dt = Math.min(100, now - last);
  last = now;
  playTime += dt;
  attackFx.update(dt);
  attackFx.draw(theme);
  // AIは普段はワーカーで同時に考える。ワーカーが使えない環境では画面側で考え、
  // 1フレームで考えすぎないよう、長く待っているAIから順に考える（必ず1人は考える）
  const t0 = performance.now();
  let thought = false;
  const order = [...players].sort((a, b) => (a.ai?.waitSince || Infinity) - (b.ai?.waitSince || Infinity));
  for (const p of order) {
    p.fx.update(dt);
    if (p.game.over) continue;
    if (p.ai) {
      const mustThink = !p.ai.worker && p.ai.needsPlan;
      const canThink = !thought || performance.now() - t0 < AI_BUDGET;
      p.ai.update(dt, canThink);
      if (mustThink && canThink) thought = true;
    }
    p.game.update(dt);
  }
  if (players.length > 1) rush(dt);
  // 脱落した人に順位をつける（同時なら同じ順位）
  const alive = players.filter(p => p.rank === null);
  const out = alive.filter(p => p.game.over);
  out.forEach(p => { p.rank = alive.length - out.length + 1; if (!p.human) sfx('out'); });
  const left = players.filter(p => p.rank === null);
  draw();

  const n = players.length;
  // 一人用のモード：目標の行数を消した、または時間になったら終わり
  if (n === 1 && !players[0].game.over) {
    const g = players[0].game;
    if (match.mode === 'sprint' && g.lines >= match.target) return finish(true);
    if (match.mode === 'ultra' && playTime >= match.target * 60000) { playTime = match.target * 60000; return finish(true); }
  }
  if ((n === 1 && players[0].game.over) || (n > 1 && left.length <= 1) || (n > 1 && players[0].human && players[0].rank)) {
    return finish(false);
  }
  requestAnimationFrame(loop);
}

// 長引いた対戦の決着用：一定時間後、全員の下から定期的にせり上がる。段数はだんだん増える
function rush(dt) {
  elapsed += dt;
  if (elapsed < RUSH_START) return;
  if (rushT === 0) { players.forEach(p => p.fx.say('おじゃまタイム！', 'acc')); sfx('rush'); }
  rushT += dt;
  if (rushT >= RUSH_EVERY) {
    rushT = 1;
    const rows = 1 + Math.floor((elapsed - RUSH_START) / 20000);
    players.forEach(p => { if (!p.game.over) p.game.receive(rows); });
  }
}

// done：一人用のモードで目標まで遊びきったか（ラインを消しきった・時間になった）
function finish(done) {
  running = false;
  const n = players.length, me = players[0];
  const left = players.filter(p => p.rank === null);
  if (n > 1 && left.length === 1) left[0].rank = 1;
  draw();

  if (n === 1) return finishSolo(me, done);
  // 最後の2人が同時に詰まったときは引き分け（1位が2人以上）
  const tie = players.filter(p => p.rank === 1).length > 1;
  let title;
  if (me.human) {
    stats.recordVs({ n, rank: me.rank, tie: tie && me.rank === 1, game: me.game, ms: playTime, rule: match.rule });
    title = me.rank === 1 ? (tie ? '引き分け' : 'あなたの優勝！') : `あなたは ${me.rank}位`;
    vibrate(me.rank === 1 ? [40, 60, 40] : 200);
    sfx(me.rank === 1 ? 'win' : 'lose');
  } else {
    const w = players.find(p => p.rank === 1);
    title = !w || tie ? '引き分け' : `P${w.i + 1} の優勝`;
    sfx('win');
  }
  showOverlay('result', title, '');
  showRanking();
  showResultStats(me, false);
}

function finishSolo(me, done) {
  const g = me.game, { mode, target } = match, label = modeLabel(mode, target);
  let title;
  if (mode === 'sprint') title = done ? 'クリア！' : 'ゲームオーバー';
  else if (mode === 'ultra') title = done ? 'タイムアップ！' : 'ゲームオーバー';
  else title = 'ゲームオーバー';
  let res = null;
  if (me.human) res = stats.recordSolo({ mode, target, rule: match.rule, game: g, ms: playTime, done });
  showOverlay('result', title, (me.human ? '' : 'AI・') + label + (res?.isNew ? '　★新記録！' : ''));
  showResultStats(me, true, res);
  vibrate(done ? [40, 60, 40] : 200);
  sfx(done || res?.isNew ? 'win' : 'lose');
}

// 結果の数字（数字と決まった文字だけ）
function showResultStats(p, solo, res = null) {
  const g = p.game, rows = [];
  const add = (k, v, hot = false) => rows.push(`<div class="srow${hot ? ' hot' : ''}"><span>${k}</span><b>${v}</b></div>`);
  if (solo && match.mode === 'sprint') add('タイム', fmtTime(playTime, 2), res?.isNew);
  add('得点', fmtNum(g.score), solo && match.mode !== 'sprint' && res?.isNew);
  add('行数', fmtNum(g.lines));
  if (!solo || match.mode === 'endless') add('時間', fmtTime(playTime, 1));
  add('置いたブロック', `${fmtNum(g.placed)}<small>（1秒に${(g.placed / Math.max(1, playTime / 1000)).toFixed(2)}個）</small>`);
  add('4行消し', `${g.clearCounts[4]}回`);
  if (g.pieces !== 'tetro') add('5行消し', `${g.clearCounts[5]}回`);
  add('最大の連続', `${g.maxCombo}連続`);
  if (res) {
    const b = res.rec.best;
    add('ベスト', b === null ? '—' : match.mode === 'sprint' ? fmtTime(b, 2) : fmtNum(b) + '点');
  }
  $('resultStats').innerHTML = (p.human ? '' : '<p class="hint">AIの結果は記録しません</p>') + rows.join('');
  $('resultStats').hidden = false;
}

function showRanking() {
  const order = [...players].sort((a, b) => (a.rank ?? 0) - (b.rank ?? 0));
  $('ranking').innerHTML = order.map(p => `
    <li><b>${p.rank ? p.rank + '位' : '残り'}</b><span>${nameOf(p.i)}${p.human ? '' : `（${aiLabel(p.i)}）`}</span><span class="num">${p.game.lines}ライン</span></li>`).join('');
  $('ranking').hidden = false;
}

function pause() {
  if (!running || paused) return;
  paused = true;
  sfx('pause');
  showOverlay('pause', '一時停止', 'AIの調整はそのまま反映されます。人数や1人めの変更は「最初から」で反映されます。');
}

function resume() {
  if (!running || !paused) return;
  paused = false;
  sfx('resume');
  hideOverlay();
  last = performance.now();
  requestAnimationFrame(loop);
}

// 音を鳴らす相手：人が操作する盤面。全員AIのときは拡大中の盤面（なければP1）
function heard(p) {
  return p.human || (!players[0]?.human && p.i === (zoomIdx ?? 0));
}

function act(a, slot = -1) {
  const me = players[0];
  if (!running || paused || !me || !me.human || me.game.over) return;
  const g = me.game;
  if (a === 'left') { if (g.move(-1)) sfx('move'); }
  else if (a === 'right') { if (g.move(1)) sfx('move'); }
  else if (a === 'down') { const id = g.pieceId, y = g.piece.y; g.softDrop(); if (g.pieceId === id && g.piece.y > y) sfx('soft'); }
  else if (a === 'rotate') { if (g.rotate()) sfx('rotate'); }
  else if (a === 'drop') g.hardDrop();
  else if (a === 'hold') { if (g.hold(slot)) sfx('hold'); }
  draw();
}

function vibrate(p) { if (!settings.fx.vibe) return; try { navigator.vibrate && navigator.vibrate(p); } catch (e) { /* 非対応なら何もしない */ } }

// ===== メニュー =====
function renderMenu() {
  $('countSeg').innerHTML = [1, 2, 3, 4].map(n =>
    `<button type="button" data-count="${n}" aria-pressed="${n === settings.count}">${n}人</button>`).join('');

  // 1人のときのモードと目標（MODES の表から作る）
  $('modeField').hidden = settings.count !== 1;
  $('modeSeg').innerHTML = Object.keys(MODES).map(k =>
    `<button type="button" data-mode="${k}" aria-pressed="${k === settings.mode}">${MODES[k].menu}</button>`).join('');
  const mm = MODES[settings.mode];
  $('targetSeg').hidden = !mm.targets;
  $('targetSeg').innerHTML = (mm.targets || []).map(t =>
    `<button type="button" data-target="${t}" aria-pressed="${t === targetOf(settings.mode)}">${t}${mm.unit}</button>`).join('');
  $('modeHint').textContent = mm.hint;

  $('colsIn').value = settings.cols;
  $('rowsIn').value = settings.rows;
  $('colsOut').textContent = settings.cols;
  $('rowsOut').textContent = settings.rows;
  $('sizeNote').hidden = !(running || paused) || (settings.cols === COLS && settings.rows === ROWS);

  $('pieceSeg').innerHTML = Object.entries(PIECE_SETS).map(([k, v]) =>
    `<button type="button" data-pieces="${k}" aria-pressed="${k === settings.pieces}">${v.name}</button>`).join('');
  $('ratioBox').hidden = settings.pieces !== 'mix';
  $('ratioIn').value = settings.pentoRatio;
  $('ratioOut').textContent = `${settings.pentoRatio}%`;
  $('pcolSeg').innerHTML = [[true, '専用の色'], [false, '4マスと同じ色']].map(([v, name]) =>
    `<button type="button" data-pcol="${v}" aria-pressed="${v === settings.pentoColor}">${name}</button>`).join('');
  $('pcolField').hidden = settings.pieces === 'tetro';

  $('nextSeg').innerHTML = [0, 1, 2, 3, 4, 5, 6].map(n =>
    `<button type="button" data-next="${n}" aria-pressed="${n === settings.next}">${n}</button>`).join('');
  $('holdSeg').innerHTML = [0, 1, 2, 3, 4, 5].map(n =>
    `<button type="button" data-hold="${n}" aria-pressed="${n === settings.hold}">${n ? n : 'なし'}</button>`).join('');
  $('pads').classList.toggle('withHold', (players[0] ? players[0].game.holdCount : settings.hold) > 0);

  $('playerList').innerHTML = Array.from({ length: settings.count }, (_, i) => {
    const human = isHumanSlot(i);
    const kind = i === 0
      ? `<div class="seg mini"><button type="button" data-p1="human" aria-pressed="${human}">人</button><button type="button" data-p1="ai" aria-pressed="${!human}">AI</button></div>`
      : `<span class="fixed">AI</span>`;
    const right = human
      ? `<span class="you">あなたが操作</span>`
      : `<button type="button" class="tune" data-tune="${i}"><span>${aiLabel(i)}</span><small>調整 ›</small></button>`;
    return `<div class="prow"><b class="pn">P${i + 1}</b>${kind}${right}</div>`;
  }).join('');

  $('themeSeg').innerHTML = THEMES.map(t => `
    <button type="button" class="swatch" data-theme-id="${t.id}" aria-pressed="${t.id === settings.theme}" style="--sw-bg:${t.bg};--sw-acc:${t.acc}">
      <span class="dots">${['I', 'O', 'T', 'Z'].map(k => `<i style="background:${t.blocks[k]}"></i>`).join('')}</span>
      <span>${t.name}</span>
    </button>`).join('');

  $('bgSeg').innerHTML = BACKGROUNDS.map(k => `
    <button type="button" class="swatch bgsw" data-bg="${k.id}" aria-pressed="${k.id === settings.bg}" style="--sw-acc:${theme.acc}">
      <span class="bgprev" data-bgprev="${k.id}"></span><span>${k.name}</span>
    </button>`).join('');
  for (const el of document.querySelectorAll('[data-bgprev]')) applyBackground(el.dataset.bgprev, el, 0.5);

  $('skinSeg').innerHTML = SKINS.map(k => `
    <button type="button" class="skin" data-skin="${k.id}" aria-pressed="${k.id === settings.skin}">
      <canvas data-sample="${k.id}"></canvas><span>${k.name}</span>
    </button>`).join('');
  for (const cv of document.querySelectorAll('[data-sample]')) drawSample(cv, SKINS.find(k => k.id === cv.dataset.sample), theme);

  // 5マスの見た目（5マスが出るルールのときだけ表示）
  $('skin5Seg').innerHTML = SKINS.map(k => `
    <button type="button" class="skin" data-skin5="${k.id}" aria-pressed="${k.id === settings.skin5}">
      <canvas data-sample5="${k.id}"></canvas><span>${k.name}</span>
    </button>`).join('');
  for (const cv of document.querySelectorAll('[data-sample5]')) drawSample5(cv, SKINS.find(k => k.id === cv.dataset.sample5), theme);
  $('skin5Field').hidden = settings.pieces === 'tetro';

  $('atkShakeSeg').innerHTML = ATTACK_SHAKE.map(k =>
    `<button type="button" data-atk-shake="${k.v}" aria-pressed="${k.v === settings.fx.atkShake}">${k.name}</button>`).join('');

  $('atkSeg').innerHTML = ATTACK_STYLES.map(k =>
    `<button type="button" class="chip" data-atk="${k.id}" aria-pressed="${k.id === settings.attackFx}">${k.name}</button>`).join('');

  $('fxSeg').innerHTML = FX_OPTIONS.map(o =>
    `<button type="button" class="chip" data-fx="${o.key}" aria-pressed="${!!settings.fx[o.key]}">${o.label}</button>`).join('')
    + `<button type="button" class="chip all" data-fx="*">${FX_OPTIONS.every(o => settings.fx[o.key]) ? 'すべてオフ' : 'すべてオン'}</button>`;

  renderRecord();
  $('pads').classList.toggle('off', running || paused ? !players[0]?.human : settings.p1 !== 'human');
}

// メニューの記録の1行と「成績」の中身（ルールや人数を変えたら作り直す）
function renderRecord() {
  $('record').textContent = settings.p1 !== 'human' ? ''
    : stats.summary({ count: settings.count, mode: settings.mode, target: targetOf(settings.mode), rule: ruleNow() });
  if ($('statsBox').open) $('statsBody').innerHTML = stats.html(ruleNow());
}

function showOverlay(kind, title, text) {
  $('ovTitle').textContent = title;
  $('ovText').textContent = text;
  $('ovText').hidden = !text;
  $('ranking').hidden = true;
  $('resultStats').hidden = true;
  $('resumeBtn').hidden = kind !== 'pause';
  $('startBtn').textContent = kind === 'menu' ? 'スタート' : kind === 'pause' ? '最初から' : 'もう一度';
  $('aiView').hidden = true;
  $('menuView').hidden = false;
  renderMenu();
  $('overlay').classList.add('on');
  $('menuView').scrollTop = 0;   // 前にスクロールした位置のままだと、結果や題名が見えないため
  sound.setDuck(0.5);
}

function hideOverlay() { $('overlay').classList.remove('on'); sound.setDuck(1); }

// ===== AIの調整画面（PARAMS の表から作る） =====
function fmt(p, v) {
  const n = p.step < 1 ? Number(v).toFixed(2) : String(v);
  return p.unit ? `${n} ${p.unit}` : n;
}

function renderPresets() {
  const cur = presetOf(settings.ais[editing]);
  $('presetSeg').innerHTML = Object.entries(PRESETS).map(([k, v]) =>
    `<button type="button" data-preset="${k}" aria-pressed="${k === cur}">${v.name}</button>`).join('')
    + `<button type="button" disabled aria-pressed="${!cur}">カスタム</button>`;
}

function renderAI() {
  const c = settings.ais[editing];
  $('aiTitle').textContent = `P${editing + 1} のAI`;
  renderPresets();
  let group = '';
  $('paramList').innerHTML = PARAMS.map(p => {
    let head = '';
    if (p.group && p.group !== group) { group = p.group; head = `<h3>${p.group}</h3>`; }
    if (p.type === 'bool') {
      return head + `
        <label class="param toggle">
          <span><b>${p.label}</b><small>${p.hint}</small></span>
          <input type="checkbox" data-key="${p.key}" ${c[p.key] ? 'checked' : ''}>
        </label>`;
    }
    return head + `
      <div class="param">
        <label for="pr-${p.key}"><b>${p.label}</b><output id="out-${p.key}">${fmt(p, c[p.key])}</output></label>
        <input type="range" id="pr-${p.key}" data-key="${p.key}" min="${p.min}" max="${p.max}" step="${p.step}" value="${c[p.key]}">
        <small>${p.hint}</small>
      </div>`;
  }).join('');
}

function openAI(i) {
  editing = i;
  renderAI();
  $('menuView').hidden = true;
  $('aiView').hidden = false;
  $('aiView').scrollTop = 0;
}

function closeAI() {
  $('aiView').hidden = true;
  $('menuView').hidden = false;
  renderMenu();
  draw();
}

$('paramList').addEventListener('input', e => {
  const key = e.target.dataset.key;
  const p = PARAMS.find(q => q.key === key);
  if (!p) return;
  const c = settings.ais[editing];
  c[key] = p.type === 'bool' ? e.target.checked : Number(e.target.value);
  if (p.type !== 'bool') $('out-' + key).textContent = fmt(p, c[key]);
  saveAIs();
  renderPresets();
});
$('presetSeg').addEventListener('click', e => {
  const k = e.target.closest('[data-preset]')?.dataset.preset;
  if (!k) return;
  Object.assign(settings.ais[editing], makeConfig(k));   // 参照を保ったまま上書き
  saveAIs();
  renderAI();
});
$('copyAll').addEventListener('click', () => {
  const src = settings.ais[editing];
  settings.ais.forEach((c, j) => { if (j !== editing) Object.assign(c, src); });
  saveAIs();
  $('copyAll').textContent = '全AIに反映しました';
  setTimeout(() => { $('copyAll').textContent = '全AIにこの設定を使う'; }, 1400);
});
$('aiBack').addEventListener('click', closeAI);
$('aiDone').addEventListener('click', closeAI);

// メニューのボタン
$('menuView').addEventListener('click', e => {
  const b = e.target.closest('button');
  if (!b) return;
  const d = b.dataset;
  if (d.count) {
    settings.count = Number(d.count);
    store.set('count', settings.count);
    renderMenu();
    if (!running && !paused) { clearPlayers(); layout(); }
  } else if (d.mode) {
    settings.mode = d.mode;                  // モードは次のゲームから
    store.set('mode', settings.mode);
    renderMenu();
    if (!running && !paused) { clearPlayers(); layout(); }
  } else if (d.target) {
    const key = settings.mode === 'sprint' ? 'sprintLines' : 'ultraMin';
    settings[key] = Number(d.target);
    store.set(key, settings[key]);
    renderMenu();
    if (!running && !paused) { clearPlayers(); layout(); }
  } else if (d.pcol) {
    settings.pentoColor = d.pcol === 'true';   // 色はすぐ変わる
    store.set('pentoColor', settings.pentoColor);
    setPentoColors(settings.pentoColor);
    applySkin5();
    renderMenu();
    draw();
  } else if (d.pieces) {
    settings.pieces = d.pieces;              // 次のゲームから
    store.set('pieces', settings.pieces);
    renderMenu();
  } else if (d.next) {
    settings.next = Number(d.next);          // 表示数はプレイ中でもすぐ変わる
    store.set('next', settings.next);
    renderMenu();
    layout();
  } else if (d.hold) {
    settings.hold = Number(d.hold);          // HOLD の数は次のゲームから
    store.set('hold', settings.hold);
    renderMenu();
    if (!running && !paused) { clearPlayers(); layout(); }
  } else if (d.p1) {
    settings.p1 = d.p1;
    store.set('p1', settings.p1);
    renderMenu();
    if (!running && !paused) { clearPlayers(); layout(); }
  } else if (d.tune) {
    openAI(Number(d.tune));
  } else if (d.themeId) {
    applyTheme(d.themeId);
  } else if (d.bg) {
    settings.bg = applyBackground(d.bg).id;
    store.set('bg', settings.bg);
    renderMenu();
  } else if (d.skin5) {
    settings.skin5 = d.skin5;
    store.set('skin5', settings.skin5);
    applySkin5();
    renderMenu();
    draw();
  } else if (d.skin) {
    settings.skin = d.skin;
    store.set('skin', settings.skin);
    renderMenu();
    draw();
  } else if (d.atkShake !== undefined) {
    settings.fx.atkShake = Number(d.atkShake);   // プレイ中でもすぐ反映
    store.set('fx', settings.fx);
    renderMenu();
  } else if (d.atk) {
    settings.attackFx = d.atk;
    store.set('attackFx', d.atk);
    renderMenu();
  } else if (d.fx) {
    if (d.fx === '*') {
      const on = !FX_OPTIONS.every(o => settings.fx[o.key]);
      FX_OPTIONS.forEach(o => { settings.fx[o.key] = on; });
    } else {
      settings.fx[d.fx] = !settings.fx[d.fx];
    }
    store.set('fx', settings.fx);
    renderMenu();
  }
});
$('startBtn').addEventListener('click', start);
// 成績：開いたときに中身を作る。「すべて消す」は押し間違えないよう2回押しで
$('statsBox').addEventListener('toggle', () => { if ($('statsBox').open) $('statsBody').innerHTML = stats.html(ruleNow()); });
let clearArmed = 0;
$('statsClear').addEventListener('click', () => {
  const b = $('statsClear');
  if (Date.now() - clearArmed > 3000) {
    clearArmed = Date.now();
    b.textContent = 'もう一度押すと消えます';
    setTimeout(() => { if (Date.now() - clearArmed >= 3000) b.textContent = '成績をすべて消す'; }, 3100);
    return;
  }
  clearArmed = 0;
  stats.clear();
  b.textContent = '消しました';
  setTimeout(() => { b.textContent = '成績をすべて消す'; }, 1400);
  renderMenu();
});
// 盤面をタップすると拡大（自分が操作している盤面は除く）。拡大中はタップで戻る
$('arena').addEventListener('click', e => {
  if (e.target.closest('#zoom')) return closeZoom();
  if (e.target.closest('.side')) return;       // HOLD・NEXT の帯は拡大しない
  const pane = e.target.closest('.pane');
  if (!pane) return;
  const i = Number(pane.dataset.i);
  if (players[i]?.human) return;
  openZoom(i);
});
$('resumeBtn').addEventListener('click', resume);
$('pauseBtn').addEventListener('click', pause);
document.addEventListener('visibilitychange', () => {
  if (document.hidden) { pause(); sound.suspend(); } else sound.resume();
});

// ===== サウンド =====
// 最初のタップで音を使えるようにし、BGMを流し始める
document.addEventListener('pointerdown', function first() {
  if (!sound.unlock()) return;
  if (!sound.bgm && settings.sound.track !== 'off') sound.setBgm(settings.sound.track);
  document.removeEventListener('pointerdown', first, true);
}, true);

const saveSound = () => store.set('sound', settings.sound);
function renderSound() {
  $('bgmSeg').innerHTML = [...TRACKS, { id: 'off', name: 'オフ' }].map(k =>
    `<button type="button" class="chip" data-track="${k.id}" aria-pressed="${k.id === settings.sound.track}">${k.name}</button>`).join('');
  $('bgmVol').value = Math.round(settings.sound.bgm * 100);
  $('sfxVol').value = Math.round(settings.sound.sfx * 100);
  $('softVol').value = Math.round(settings.sound.soft * 100);
  $('softOut').textContent = $('softVol').value;
  $('bgmOut').textContent = $('bgmVol').value;
  $('sfxOut').textContent = $('sfxVol').value;
}
$('sfxGrid').innerHTML = Object.entries(SFX).map(([k, v]) =>
  `<button type="button" class="chip" data-sfx="${k}">${v.name}</button>`).join('');
$('sfxGrid').addEventListener('click', e => {
  const k = e.target.closest('[data-sfx]')?.dataset.sfx;
  if (k && sound.unlock()) sound.play(k, true);
});
$('bgmSeg').addEventListener('click', e => {
  const id = e.target.closest('[data-track]')?.dataset.track;
  if (!id) return;
  settings.sound.track = id;
  saveSound();
  renderSound();
  if (sound.unlock()) sound.setBgm(id);   // 'off' なら止まる
});
for (const [id, key] of [['bgmVol', 'bgm'], ['sfxVol', 'sfx'], ['softVol', 'soft']]) {
  $(id).addEventListener('input', e => {
    settings.sound[key] = Number(e.target.value) / 100;
    $(key + 'Out').textContent = e.target.value;
    sound.applyVolume();
    saveSound();
  });
}
// やわらかさ・効果音の音量を決めたら、試しに鳴らす
for (const id of ['softVol', 'sfxVol']) $(id).addEventListener('change', () => { if (sound.unlock()) { sound.play('clear2', true); sound.play('hard', true); } });
// メニューのボタンを押したときの音（スタート・再開はそれぞれの音を鳴らす）
$('overlay').addEventListener('click', e => {
  const b = e.target.closest('button');
  if (b && !b.matches('#startBtn, #resumeBtn, [data-sfx]')) sfx('tap');
});
renderSound();

// HOLD の枠をタップすると、その枠と入れ替える
$('side0').addEventListener('pointerdown', e => {
  const v = views[0];
  if (!v?.sctx || !players[0]?.human) return;
  const r = $('side0').getBoundingClientRect();
  const slot = holdSlotAt(e.clientY - r.top, v.u, holdCount());
  if (slot >= 0) { e.preventDefault(); act('hold', slot); }
});

// ===== おじゃまのルール（次のゲームから） =====
function renderGarbage() {
  $('delayIn').value = settings.garbageDelay;
  $('delayOut').textContent = (settings.garbageDelay / 1000).toFixed(2) + '秒';
  $('comboIn').value = settings.comboRate;
  $('comboOut').textContent = '×' + settings.comboRate.toFixed(2);
  const ex = [2, 3, 4, 5].map(c => `${c}連続 +${Math.floor(settings.comboRate * (c - 1) + 1e-9)}`).join('・');
  $('comboEx').textContent = `消した行のぶんに加えて送る段数：${ex}`;
}
$('delayIn').addEventListener('input', e => { settings.garbageDelay = Number(e.target.value); store.set('garbageDelay', settings.garbageDelay); renderGarbage(); });
$('comboIn').addEventListener('input', e => { settings.comboRate = Number(e.target.value); store.set('comboRate', settings.comboRate); renderGarbage(); });
// −／＋ボタン：0.01（秒）ずつ。押しっぱなしで続けて変わる
const GARBAGE_RANGE = { garbageDelay: [0, 5000], comboRate: [0, 3] };
function adjust(key, d) {
  const [lo, hi] = GARBAGE_RANGE[key];
  settings[key] = Math.round(Math.min(hi, Math.max(lo, settings[key] + d)) * 100) / 100;
  store.set(key, settings[key]);
  renderGarbage();
}
for (const b of document.querySelectorAll('[data-adj]')) {
  let t1, t2;
  const stop = () => { clearTimeout(t1); clearInterval(t2); };
  b.addEventListener('pointerdown', e => {
    e.preventDefault();
    const go = () => adjust(b.dataset.adj, Number(b.dataset.d));
    go();
    t1 = setTimeout(() => { t2 = setInterval(go, 60); }, 400);
  });
  ['pointerup', 'pointerleave', 'pointercancel'].forEach(ev => b.addEventListener(ev, stop));
}
renderGarbage();

// 盤面の大きさ：プレイ中は次のゲームから。ゲーム前ならすぐ見た目に反映
function changeSize(cols, rows) {
  settings.cols = cols;
  settings.rows = rows;
  store.set('cols', cols);
  store.set('rows', rows);
  $('colsOut').textContent = cols;
  $('rowsOut').textContent = rows;
  if (!running && !paused) { setSize(cols, rows); clearPlayers(); layout(); }
  $('sizeNote').hidden = !(running || paused) || (cols === COLS && rows === ROWS);
  renderRecord();
}
$('colsIn').addEventListener('input', e => changeSize(Number(e.target.value), settings.rows));
$('rowsIn').addEventListener('input', e => changeSize(settings.cols, Number(e.target.value)));
$('sizeReset').addEventListener('click', () => { changeSize(10, 20); renderMenu(); });
$('zpages').addEventListener('click', e => { if (e.target.closest('.zpage')) closeZoom(); });   // 盤面をタップで閉じる
$('zclose').addEventListener('click', closeZoom);
$('zprev').addEventListener('click', () => goZoom(-1));
$('znext').addEventListener('click', () => goZoom(1));
$('zpages').addEventListener('scroll', () => {
  const z = $('zpages'), i = Math.round(z.scrollLeft / z.clientWidth);
  if (zoomIdx !== null && i !== zoomIdx && players[i]) { zoomIdx = i; showZoomPos(); }
}, { passive: true });
document.addEventListener('keydown', e => {   // 拡大中、自分が操作していなければ左右キーで切り替え
  if (zoomIdx === null || players[0]?.human) return;
  if (e.key === 'ArrowLeft') goZoom(-1);
  else if (e.key === 'ArrowRight') goZoom(1);
  else if (e.key === 'Escape') { closeZoom(); e.stopImmediatePropagation(); }   // 一時停止まではしない
});

bindControls({
  buttons: document.querySelectorAll('[data-act]'),
  surface: $('p1'),
  cellSize: () => views[0]?.cell || 20,
  act,
  pause: () => (paused ? resume() : pause()),
  // メニューが開いている間は、キーをゲームに使わない（スライダーやボタンをキーで操作できるように）
  active: () => !$('overlay').classList.contains('on'),
});

// 5マスの割合（4マス＋5マスのとき、次のゲームから）
$('ratioIn').addEventListener('input', e => {
  settings.pentoRatio = Number(e.target.value);
  store.set('pentoRatio', settings.pentoRatio);
  $('ratioOut').textContent = `${settings.pentoRatio}%`;
  renderRecord();
});

// ===== 画面の高さ =====
// アプリの中の表示では、ページを入れる枠が「実際に見えている範囲」より高いことがある
// （窓の高さを測っても枠の高さしか分からない）。そこで、ページ全体を覆う見えない目印を置き、
// 画面に実際に映っている部分の大きさを調べて、ゲームをその範囲に収める
let winH = 0, visTop = 0, visH = 0;
function applyAppHeight() {
  const h = visH > 120 && visH < winH - 2 ? visH : winH;           // 見えている範囲が分かればそちらを使う
  const top = visH > 120 && visH < winH - 2 ? visTop : 0;
  if (h > 0) document.documentElement.style.setProperty('--app-h', Math.round(h) + 'px');
  document.documentElement.style.setProperty('--app-top', Math.round(top) + 'px');
}
function fitAppHeight() {
  winH = window.visualViewport?.height || window.innerHeight;
  applyAppHeight();
}
fitAppHeight();
window.addEventListener('resize', fitAppHeight);
window.visualViewport?.addEventListener('resize', fitAppHeight);
window.addEventListener('orientationchange', () => setTimeout(fitAppHeight, 300));

// 見えない目印（ページの上端から下端まで）が画面にどれだけ映っているかを見張る
const marker = document.createElement('div');
marker.setAttribute('aria-hidden', 'true');
marker.style.cssText = 'position:fixed;left:0;top:0;width:1px;height:100%;opacity:0;pointer-events:none;z-index:-1';
document.body.appendChild(marker);
if ('IntersectionObserver' in window) {
  const steps = Array.from({ length: 101 }, (_, i) => i / 100);
  new IntersectionObserver(entries => {
    const r = entries[entries.length - 1].intersectionRect;
    if (!r || r.height <= 0) return;
    visTop = r.top;
    visH = r.height;
    applyAppHeight();
  }, { threshold: steps }).observe(marker);
}

// ===== 起動 =====
setPentoColors(settings.pentoColor);
applySkin5();
setSize(settings.cols, settings.rows);
settings.bg = applyBackground(settings.bg).id;   // 表に無い id なら無地に戻す
applyTheme(settings.theme);
showOverlay('menu', 'ブロック落とし', '');
layout();
window.addEventListener('resize', () => attackFx.resize());
const ro = new ResizeObserver(layout);
ro.observe($('arena'));
// 名前欄の高さが変わったら（文字の読み込みや文字の大きさの設定）配置し直す
let lastTagSize = '';
const tagRo = new ResizeObserver(() => {
  const t = $('p1').closest('.pane').querySelector('.tag'), size = t.offsetWidth + 'x' + t.offsetHeight;
  if (size !== lastTagSize) { lastTagSize = size; layout(); }
});
tagRo.observe($('p1').closest('.pane').querySelector('.tag'));
document.fonts?.ready.then(() => layout());
