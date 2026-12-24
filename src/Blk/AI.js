// ワーカーの中で問い合わせを受け取り、答えを返すための橋渡し
export const onAsk = f => () => { self.onmessage = e => f(e.data.id)(e.data.req)(); };
export const answer = id => res => () => { self.postMessage({ id, res }); };
