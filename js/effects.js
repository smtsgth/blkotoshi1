import * as F from '../output/Blk.Effects/index.js';
// 演出の窓口。演出の中身（光・粒・ゆれ・文字）は PureScript（src/Blk/Effects.purs）にあり、
// ここはメニュー用の表と、画面側から今までどおり呼べる Effects を用意するだけ。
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

// おじゃまのときの揺れの強さ（opts.atkShake に入る値）
export const ATTACK_SHAKE = [
  { v: 0,   name: 'なし' },
  { v: 0.5, name: '弱い' },
  { v: 1,   name: 'ふつう' },
  { v: 1.8, name: '強い' },
];

// 盤面1つぶんの演出
export class Effects {
  constructor(opts) {
    this.fx = F.newFx(opts)();
  }

  // 消した行数と連続回数を知らせる先（盤面の横に出すのは画面側）
  set onCallout(f) { F.setOnCallout(this.fx)(a => b => () => f?.(a, b))(); }

  // info.raw は PureScript のままの形（js/engine.js が付ける）
  onLock(info) { F.onLock(this.fx)(info.raw)(); }
  sent(n, to) { F.sent(this.fx)(n)(to)(); }
  hit(n) { F.hit(this.fx)(n)(); }
  onGarbage(n) { F.onGarbage(this.fx)(n)(); }
  say(text, tone = 'ink', size = 1, pop = false) { F.say(this.fx)(text)(tone === 'acc')(size)(pop)(); }
  update(dt) { F.update(this.fx)(dt)(); }
}
