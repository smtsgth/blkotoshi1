// 効果音と BGM の窓口。音の中身（効果音の表・曲・やわらかさ）は PureScript（src/Blk/Sound.purs）、
// Web Audio の呼び出しは src/Blk/Audio.js
import * as S from '../output/Blk.Sound/index.js';

// 効果音の一覧（name はメニューの試聴ボタンに出る）と、BGM の一覧
export const SFX = Object.fromEntries(S.sfxList.map(x => [x.id, { name: x.name }]));
export const TRACKS = S.tracks;

export class Sound {
  // opts: { sfx: 0〜1, bgm: 0〜1, soft: 0〜1, track: id | 'off' } への参照。鳴らすたびに読み直す
  constructor(opts) {
    this.opts = opts;
    this.s = S.newSound(() => ({ sfx: +opts.sfx || 0, bgm: +opts.bgm || 0, soft: +(opts.soft ?? 0) || 0 }))();
  }
  // ブラウザの決まりで、音はタップなどの操作のあとでないと鳴らせない
  unlock() { return S.unlock(this.s)(); }
  applyVolume() { S.applyVolume(this.s)(); }
  setDuck(v) { S.setDuck(this.s)(v)(); }
  suspend() { S.suspend(this.s)(); }
  resume() { S.resume(this.s)(); }
  play(name, force = false, arg = 0) { S.play(this.s)(name)(force)(arg | 0)(); }
  setBgm(id) { S.setBgm(this.s)(id)(); }
  stopBgm() { S.stopBgm(this.s)(); }
  get bgm() { return S.hasBgm(this.s)(); }
}
