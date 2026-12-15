// 成績の窓口。記録の中身（モードの表・記録のしかた・表示）は PureScript（src/Blk/Stats.purs）。
// ここは端末への保存（「blk-stats」）と、main.js から今までどおりの形で呼べるようにするだけ。
// 記録をつけるのは人が操作したゲームだけ
import * as P from '../output/Blk.Stats/index.js';

// 一人用のモード。目標（行数・分）は targets から選ぶ（エンドレスは targets なし）
export const MODES = Object.fromEntries(P.modes.map(m => [m.id, m.targets.length
  ? { name: m.name, menu: m.menu, unit: m.unit, targets: m.targets, def: m.def, hint: m.hint }
  : { name: m.name, menu: m.menu, hint: m.hint }]));

const int = x => Math.round(Number(x) || 0);
const tgt = t => int(t ?? 0);
export const modeLabel = (mode, target) => P.modeLabel(mode)(tgt(target));
export const fmtTime = (ms, digits = 1) => P.fmtTime(Number(ms) || 0)(digits);
const rule = r => ({ cols: int(r.cols), rows: int(r.rows), pieces: String(r.pieces), pentoRatio: int(r.pentoRatio) });
export const ruleKey = r => P.ruleKey(rule(r));
export const ruleName = r => P.ruleName(rule(r));
// ゲーム（js/engine.js の Game）から、記録に使う数だけを取り出す
const info = g => ({ score: int(g.score), lines: int(g.lines), placed: int(g.placed), quads: int(g.clearCounts[4]), pentas: int(g.clearCounts[5]), maxCombo: int(g.maxCombo) });

export class Stats {
  constructor(store) {
    this.store = store;
    this.data = this.load();
  }
  load() {
    const old = { best: Number(this.store.get('best', 0)) || 0, win: int(this.store.get('win', 0)), games: int(this.store.get('games', 0)) };
    return P.load(this.store.get('stats', null))(old);
  }
  save() { this.store.set('stats', this.data); }
  clear() { this.data = P.empty; this.save(); }
  soloBest(mode, target, r) { return P.soloBest(this.data)(mode)(tgt(target))(rule(r)).value0 ?? null; }

  // 一人用の結果を記録する。返り値：{ isNew: 新記録か, rec: そのモードの記録 }
  recordSolo({ mode, target, rule: r, game, ms, done }) {
    const res = P.recordSolo(Date.now())({ mode, target: tgt(target), rule: rule(r), game: info(game), ms: Number(ms) || 0, done: !!done })(this.data);
    this.data = res.data;
    this.save();
    return { isNew: res.isNew, rec: res.rec };
  }
  // 対戦の結果を記録する（人数ごと）
  recordVs({ n, rank, tie, game, ms, rule: r }) {
    this.data = P.recordVs(Date.now())({ n: int(n), rank: int(rank), tie: !!tie, game: info(game), ms: Number(ms) || 0, rule: rule(r) })(this.data);
    this.save();
  }
  vsTotal() { return P.vsTotal(this.data); }
  summary({ count, mode, target, rule: r }) { return P.summary(this.data)({ count: int(count), mode, target: tgt(target), rule: rule(r) }); }
  html(r) { return P.html(this.data)(rule(r)); }
}
