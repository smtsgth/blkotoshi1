// キャンバスに描く命令の橋渡し（PureScript からブラウザの描画機能を呼ぶ）
export const fillStyleImpl = (c, s) => { c.fillStyle = s; };
export const fillGradientImpl = (c, g) => { c.fillStyle = g; };
export const strokeStyleImpl = (c, s) => { c.strokeStyle = s; };
export const lineWidthImpl = (c, w) => { c.lineWidth = w; };
export const lineJoinImpl = (c, s) => { c.lineJoin = s; };
export const alphaImpl = (c, a) => { c.globalAlpha = a; };
export const getAlphaImpl = c => c.globalAlpha;
export const fillRectImpl = (c, x, y, w, h) => c.fillRect(x, y, w, h);
export const strokeRectImpl = (c, x, y, w, h) => c.strokeRect(x, y, w, h);
export const clearRectImpl = (c, x, y, w, h) => c.clearRect(x, y, w, h);
export const beginPathImpl = c => c.beginPath();
export const moveToImpl = (c, x, y) => c.moveTo(x, y);
export const lineToImpl = (c, x, y) => c.lineTo(x, y);
export const quadImpl = (c, cx, cy, x, y) => c.quadraticCurveTo(cx, cy, x, y);
export const arcImpl = (c, x, y, r) => c.arc(x, y, r, 0, Math.PI * 2);
export const ellipseImpl = (c, x, y, rx, ry, rot) => c.ellipse(x, y, rx, ry, rot, 0, Math.PI * 2);
// 角の丸い四角（古いブラウザでは角なし）
export const roundRectImpl = (c, x, y, w, h, r) => { if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); };
export const fillImpl = c => c.fill();
export const strokeImpl = c => c.stroke();
export const saveImpl = c => c.save();
export const restoreImpl = c => c.restore();
export const translateImpl = (c, x, y) => c.translate(x, y);
export const scaleImpl = (c, x, y) => c.scale(x, y);
export const rotateImpl = (c, a) => c.rotate(a);
export const drawImageImpl = (c, img, x, y, w, h) => c.drawImage(img, x, y, w, h);
export const radialImpl = (c, x0, y0, r0, x1, y1, r1) => c.createRadialGradient(x0, y0, r0, x1, y1, r1);
export const linearImpl = (c, x0, y0, x1, y1) => c.createLinearGradient(x0, y0, x1, y1);
export const addStopImpl = (g, o, s) => g.addColorStop(o, s);
export const fontImpl = (c, f) => { c.font = f; };
export const measureImpl = (c, t) => c.measureText(t).width;
export const fillTextImpl = (c, t, x, y) => c.fillText(t, x, y);
export const strokeTextImpl = (c, t, x, y) => c.strokeText(t, x, y);
export const textAlignImpl = (c, s) => { c.textAlign = s; };
export const textBaselineImpl = (c, s) => { c.textBaseline = s; };
export const pixelRatio = () => window.devicePixelRatio || 1;

// キャンバスを表示サイズに合わせ、高解像度画面でもくっきり描けるようにする
// opaque：毎回全体を塗る盤面は不透明にする（後ろと重ね合わせずにすみ、Firefox などで軽くなる）。最初に呼んだときだけ効く
export const sizeCanvasImpl = (cv, w, h, opaque) => {
  const d = window.devicePixelRatio || 1;
  cv.style.width = w + 'px';
  cv.style.height = h + 'px';
  cv.width = Math.round(w * d);
  cv.height = Math.round(h * d);
  const ctx = cv.getContext('2d', { alpha: !opaque });
  ctx.setTransform(d, 0, 0, d, 0, 0);
  return ctx;
};
// 画面に重ねるキャンバスを、描くものがないときは隠す（隠しておけば重ね合わせの手間がかからない）
export const setShownImpl = (cv, shown) => { cv.style.visibility = shown ? 'visible' : 'hidden'; };

// 画面に出さない小さなキャンバス（ブロック1マスの絵を作り置きするため）。s は表示の大きさ、d は画素の倍率
export const spriteImpl = (s, d) => {
  const img = document.createElement('canvas');
  img.width = img.height = Math.max(1, Math.ceil(s * d));
  const ctx = img.getContext('2d');
  ctx.scale(img.width / s, img.height / s);
  return { img, ctx };
};
export const lineCapImpl = (c, s) => { c.lineCap = s; };
// 画面全体に重ねるキャンバスを、窓の大きさに合わせる
export const fitWindowImpl = cv => {
  const d = window.devicePixelRatio || 1, w = window.innerWidth, h = window.innerHeight;
  cv.width = Math.round(w * d);
  cv.height = Math.round(h * d);
  const ctx = cv.getContext('2d');
  ctx.setTransform(d, 0, 0, d, 0, 0);
  return { ctx, w, h };
};
// 画面に出さないキャンバス（盤面の止まっている部分を作り置きするため）。sizeCanvas と同じ画素の並びにする
export const layerImpl = (w, h) => {
  const d = window.devicePixelRatio || 1;
  const img = document.createElement('canvas');
  img.width = Math.round(w * d);
  img.height = Math.round(h * d);
  const ctx = img.getContext('2d');
  ctx.setTransform(d, 0, 0, d, 0, 0);
  return { img, ctx };
};
// 作り置きを、今の位置に画素をそろえてそのまま写す（拡大・縮小しないので、直接描いたのと同じ絵になる）
export const pasteImpl = (c, img) => {
  const t = c.getTransform();
  c.save();
  c.setTransform(1, 0, 0, 1, t.e, t.f);
  c.drawImage(img, 0, 0);
  c.restore();
};
