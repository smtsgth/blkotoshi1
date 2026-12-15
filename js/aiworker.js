// AI の思考を画面とは別の処理（ワーカー）で行う入口。重い先読みをしても画面が止まらず、
// AI どうしで順番待ちもしない。考える中身は PureScript（src/Blk/AI.purs）
import { decide } from '../output/Blk.AI/index.js';

self.onmessage = e => {
  const { id, req } = e.data;
  self.postMessage({ id, res: decide(req)() });
};
