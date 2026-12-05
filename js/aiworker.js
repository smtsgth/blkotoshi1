// AIの思考を画面とは別の処理（ワーカー）で行う。重い先読みをしても画面が止まらず、
// AIどうしで順番待ちもしない
import { decide } from './ai.js';

self.onmessage = e => {
  const { id, req } = e.data;
  self.postMessage({ id, res: decide(req) });
};
