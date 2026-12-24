// 学習ワーカーの橋渡し：メッセージの受け取り・送り、少しあとにもう一度呼ぶ、時刻
export const onCommand = f => () => { self.onmessage = e => f(e.data)(); };
export const postToPage = m => () => { self.postMessage(m); };
// setTimeout はタブが裏に回ると、1秒に1回ほどにまで間引かれる。MessageChannel なら間引かれず、裏でも学習が進む
// （このファイルは Node の道具からも読まれるので、MessageChannel は使うときに作る）
let ch = null, next = null;
export const later = f => () => {
  if (!ch) {
    ch = new MessageChannel();
    ch.port1.onmessage = () => { const g = next; next = null; if (g) g(); };
  }
  next = f;
  ch.port2.postMessage(0);
};
export const now = () => performance.now();
