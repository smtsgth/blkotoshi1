// 成績：一人用モードの記録（モード・ルールごと）、対戦の勝敗（人数ごと）、通算、最近の結果。
// 端末に「blk-stats」として保存する。記録をつけるのは人が操作したゲームだけ
import { PIECE_SETS } from './engine.js';

// 一人用のモード。目標（行数・分）は targets から選ぶ
export const MODES = {
  endless: { name: 'エンドレス', menu: 'エンドレス', hint: '詰まるまで続けて、得点を競います。' },
  sprint:  { name: 'ライン', menu: 'ライン消し', unit: 'ライン', targets: [20, 40, 100], def: 40, hint: '決めた行数を消すまでのタイムを競います。' },
  ultra:   { name: '分間', menu: '時間制限', unit: '分', targets: [1, 2, 3, 5], def: 2, hint: '決めた時間のうちに、どれだけ得点できるかを競います。' },
};
export const modeLabel = (mode, target) => mode === 'endless' ? MODES.endless.name : `${target}${MODES[mode].name}`;

const RECENT = 10;   // 最近の結果を何件残すか

// 時間の表示 1:23.4（digits=2 なら 1:23.45）
export function fmtTime(ms, digits = 1) {
  ms = Math.max(0, ms);
  const m = Math.floor(ms / 60000), s = (ms % 60000) / 1000;
  const str = s.toFixed(digits).padStart(digits + 3, '0');
  return `${m}:${str}`;
}
const NUM = new Intl.NumberFormat('ja-JP');
const num = n => NUM.format(n);
function fmtDate(t) {
  const d = new Date(t), p = n => String(n).padStart(2, '0');
  return `${d.getMonth() + 1}/${p(d.getDate())} ${p(d.getHours())}:${p(d.getMinutes())}`;
}
function fmtLong(ms) {
  const h = Math.floor(ms / 3600000), m = Math.floor(ms / 60000) % 60;
  return h ? `${h}時間${m}分` : `${m}分`;
}

// 記録はルール（盤面の大きさ・出てくるブロック）ごとに分ける。大きさが違うと比べられないため
export function ruleKey({ cols, rows, pieces, pentoRatio }) {
  return `${cols}x${rows}|${pieces}${pieces === 'mix' ? ':' + pentoRatio : ''}`;
}
export function ruleName({ cols, rows, pieces, pentoRatio }) {
  const set = PIECE_SETS[pieces]?.name || '';
  return `幅${cols}×高さ${rows}・${set}${pieces === 'mix' ? `（5マス${pentoRatio}%）` : ''}`;
}

const blankTotal = () => ({ games: 0, time: 0, lines: 0, placed: 0, quads: 0, pentas: 0, maxCombo: 0 });

export class Stats {
  constructor(store) {
    this.store = store;
    this.data = this.load();
  }

  load() {
    const s = this.store.get('stats', null);
    const d = { solo: {}, vs: {}, total: blankTotal(), recent: [], legacy: { win: 0, games: 0 } };
    if (!s) {
      // 前の版の記録（一人用のベスト・対戦の勝敗）を引き継ぐ。前の版は標準のルールしか記録を分けていなかった
      const best = this.store.get('best', 0);
      if (best > 0) d.solo['endless|10x20|tetro'] = { best, plays: 0 };
      d.legacy = { win: this.store.get('win', 0), games: this.store.get('games', 0) };
      return d;
    }
    // 後から項目が増えても動くように、無いものは初期値で補う
    return {
      solo: s.solo || {},
      vs: s.vs || {},
      total: { ...blankTotal(), ...(s.total || {}) },
      recent: Array.isArray(s.recent) ? s.recent : [],
      legacy: { win: 0, games: 0, ...(s.legacy || {}) },
    };
  }

  save() { this.store.set('stats', this.data); }

  clear() {
    this.data = { solo: {}, vs: {}, total: blankTotal(), recent: [], legacy: { win: 0, games: 0 } };
    this.save();
  }

  addTotal(g, ms) {
    const t = this.data.total;
    t.games++;
    t.time += Math.round(ms);
    t.lines += g.lines;
    t.placed += g.placed;
    t.quads += g.clearCounts[4];
    t.pentas += g.clearCounts[5];
    t.maxCombo = Math.max(t.maxCombo, g.maxCombo);
  }

  addRecent(text, rule) {
    this.data.recent.unshift({ t: Date.now(), text, rule });
    this.data.recent.length = Math.min(this.data.recent.length, RECENT);
  }

  soloKey(mode, target, rule) { return `${mode}${mode === 'endless' ? '' : target}|${ruleKey(rule)}`; }
  soloBest(mode, target, rule) { return this.data.solo[this.soloKey(mode, target, rule)] || null; }

  // 一人用の結果を記録する。done：目標を達成したか（40ラインを消しきった、時間まで続けた）
  // 返り値：{ isNew: 新記録か, rec: そのモードの記録 }
  recordSolo({ mode, target, rule, game, ms, done }) {
    const key = this.soloKey(mode, target, rule);
    const rec = this.data.solo[key] = { best: null, plays: 0, done: 0, ...(this.data.solo[key] || {}) };
    rec.plays++;
    let isNew = false;
    if (mode === 'sprint') {
      // タイムは消しきったときだけ。短いほど良い
      if (done) {
        rec.done++;
        if (rec.best === null || ms < rec.best) { rec.best = Math.round(ms); rec.at = Date.now(); isNew = true; }
      }
    } else if (game.score > 0 && (rec.best === null || game.score > rec.best)) {
      rec.best = game.score; rec.at = Date.now(); isNew = true;
    }
    if (mode === 'endless') rec.lines = Math.max(rec.lines || 0, game.lines);
    this.addTotal(game, ms);
    const label = modeLabel(mode, target);
    const res = mode === 'sprint' ? (done ? fmtTime(ms, 2) : `${game.lines}/${target}ライン（失敗）`) : `${num(game.score)}点`;
    this.addRecent(`${label}　${res}${isNew ? '　★新記録' : ''}`, ruleName(rule));
    this.save();
    return { isNew, rec };
  }

  // 対戦の結果を記録する（人数ごと）
  recordVs({ n, rank, tie, game, ms, rule }) {
    const v = this.data.vs[n] = { games: 0, win: 0, ranks: [0, 0, 0, 0], ...(this.data.vs[n] || {}) };
    v.games++;
    if (rank === 1 && !tie) v.win++;
    if (rank >= 1 && rank <= 4) v.ranks[rank - 1]++;
    this.addTotal(game, ms);
    this.addRecent(`${n}人対戦　${tie ? '引き分け' : rank === 1 ? '優勝' : rank + '位'}・${game.lines}ライン`, ruleName(rule));
    this.save();
  }

  vsTotal() {
    const vs = Object.values(this.data.vs);
    return {
      win: this.data.legacy.win + vs.reduce((a, v) => a + v.win, 0),
      games: this.data.legacy.games + vs.reduce((a, v) => a + v.games, 0),
    };
  }

  // メニューの1行：いま選んでいるモード（または人数）の記録
  summary({ count, mode, target, rule }) {
    if (count > 1) {
      const v = this.data.vs[count];
      return v ? `${count}人対戦 ${v.win}勝 / ${v.games}戦` : `${count}人対戦 まだ記録がありません`;
    }
    const rec = this.soloBest(mode, target, rule);
    const label = modeLabel(mode, target);
    if (!rec || rec.best === null) return `${label} まだ記録がありません`;
    return `${label} ベスト ${mode === 'sprint' ? fmtTime(rec.best, 2) : num(rec.best) + '点'}`;
  }

  // 「成績」の中身（数字と決まった文字だけ。入力された文字は入らない）
  html(rule) {
    const d = this.data, row = (a, b) => `<div class="srow"><span>${a}</span><b>${b}</b></div>`;
    let h = `<h3>一人用</h3><p class="hint">${ruleName(rule)} の記録</p>`;
    for (const [mode, m] of Object.entries(MODES)) {
      for (const target of m.targets || [null]) {
        const rec = this.soloBest(mode, target, rule);
        let v = '—';
        if (rec && rec.best !== null) {
          v = mode === 'sprint' ? `${fmtTime(rec.best, 2)}<small>（${rec.done}/${rec.plays}回クリア）</small>`
            : `${num(rec.best)}点<small>（${rec.plays}回）</small>`;
          if (mode === 'endless' && rec.lines) v += `<small>・最多 ${num(rec.lines)}ライン</small>`;
        } else if (rec?.plays) v = `—<small>（${rec.plays}回）</small>`;
        h += row(modeLabel(mode, target), v);
      }
    }
    h += '<h3>対戦</h3>';
    let any = false;
    for (const n of [2, 3, 4]) {
      const v = d.vs[n];
      if (!v) continue;
      any = true;
      const rate = v.games ? Math.round(v.win / v.games * 100) : 0;
      const ranks = v.ranks.slice(0, n).map((c, k) => `${k + 1}位 ${c}`).join('・');
      h += row(`${n}人`, `${v.win}勝 / ${v.games}戦<small>（勝率${rate}%）</small>`) + `<p class="hint sr">${ranks}</p>`;
    }
    if (d.legacy.games) { any = true; h += row('人数別になる前', `${d.legacy.win}勝 / ${d.legacy.games}戦`); }
    if (!any) h += '<p class="hint">まだ記録がありません</p>';
    const t = d.total;
    h += '<h3>通算（あなたが遊んだぶん）</h3>'
      + row('遊んだ回数', `${num(t.games)}回`) + row('遊んだ時間', fmtLong(t.time))
      + row('消した行数', num(t.lines)) + row('置いたブロック', num(t.placed))
      + row('4行消し', `${num(t.quads)}回`) + row('5行消し', `${num(t.pentas)}回`) + row('最大の連続', `${t.maxCombo}連続`);
    h += '<h3>最近の結果</h3>';
    h += d.recent.length
      ? '<ol class="recent">' + d.recent.map(r => `<li><span class="dt">${fmtDate(r.t)}</span><span>${r.text}<small>${r.rule}</small></span></li>`).join('') + '</ol>'
      : '<p class="hint">まだ記録がありません</p>';
    return h;
  }
}
