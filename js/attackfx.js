// おじゃまを送ったときの演出の窓口。中身は PureScript（src/Blk/AttackFx.purs）
import * as A from '../output/Blk.AttackFx/index.js';

export const STYLES = A.styles;

export class AttackFx {
  constructor(canvas) { this.fx = A.newAttackFx(canvas)(); }
  resize() { A.resize(this.fx)(); }
  clear() { A.clear(this.fx)(); }
  // from, to: 盤面の画面上の位置（getBoundingClientRect）。onHit は届いたときに呼ばれる
  send(style, from, to, n, onHit) {
    const r = x => ({ left: x.left, top: x.top, width: x.width, height: x.height });
    A.send(this.fx)(style)(r(from))(r(to))(n)(() => { onHit?.(); })();
  }
  update(dt) { A.update(this.fx)(dt)(); }
  draw(theme) { A.draw(this.fx)(theme)(); }
}
