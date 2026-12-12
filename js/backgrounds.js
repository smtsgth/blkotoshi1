// 画面の背景の模様。色はテーマの CSS 変数（--bg 背景、--btn ボタン、--acc 強調、--panel 枠）から作るので、
// テーマを変えると模様の色も変わる。文字が読みにくくならないよう、どれも薄く。
// image：background-image、size：background-size（省略で auto）
const mix = (c, p, base = 'var(--bg)') => `color-mix(in srgb, ${c} ${p}%, ${base})`;

export const BACKGROUNDS = [
  { id: 'plain', name: '無地', image: 'none' },
  {
    id: 'dots', name: '水玉',
    image: `radial-gradient(circle, ${mix('var(--btn)', 75)} 22%, transparent 24%), radial-gradient(circle, ${mix('var(--panel)', 55)} 22%, transparent 24%)`,
    size: '32px 32px', position: '0 0, 16px 16px',
  },
  {
    id: 'stripe', name: 'ストライプ',
    image: `repeating-linear-gradient(135deg, transparent 0 16px, ${mix('var(--btn)', 40)} 16px 32px)`,
  },
  {
    id: 'check', name: 'チェック',
    image: `conic-gradient(${mix('var(--btn)', 38)} 25%, transparent 0 50%, ${mix('var(--btn)', 38)} 0 75%, transparent 0)`,
    size: '44px 44px',
  },
  {
    id: 'fuwari', name: 'ふんわり',
    image: `radial-gradient(circle at 12% 18%, ${mix('var(--acc)', 22)} 0, transparent 34%), `
      + `radial-gradient(circle at 88% 30%, ${mix('var(--btn)', 90)} 0, transparent 38%), `
      + `radial-gradient(circle at 25% 85%, ${mix('var(--btn)', 80)} 0, transparent 36%), `
      + `radial-gradient(circle at 80% 90%, ${mix('var(--acc)', 16)} 0, transparent 32%), `
      + `linear-gradient(180deg, ${mix('var(--panel)', 35)}, var(--bg))`,
  },
  {
    id: 'kirakira', name: 'きらきら',
    image: `radial-gradient(circle at 20% 30%, ${mix('var(--panel)', 90)} 0 2px, transparent 3px), `
      + `radial-gradient(circle at 70% 15%, ${mix('var(--acc)', 45)} 0 1.5px, transparent 2.5px), `
      + `radial-gradient(circle at 55% 65%, ${mix('var(--panel)', 90)} 0 1.5px, transparent 2.5px), `
      + `radial-gradient(circle at 85% 80%, ${mix('var(--btn)', 100)} 0 3px, transparent 4px), `
      + `radial-gradient(circle at 10% 85%, ${mix('var(--acc)', 35)} 0 2px, transparent 3px), `
      + `radial-gradient(circle at 35% 50%, ${mix('var(--btn)', 100)} 0 2.5px, transparent 3.5px)`,
    size: '120px 120px',
  },
];

// 背景を画面（body）に当てる。el を渡すと、その要素（メニューの見本）に当てる。
// scale：模様の大きさの倍率（見本は小さな枠なので、模様も小さくして柄が分かるように）
export function applyBackground(id, el = document.body, scale = 1) {
  const b = BACKGROUNDS.find(k => k.id === id) || BACKGROUNDS[0];
  const sc = v => (v || '').replace(/([\d.]+)px/g, (_, n) => n * scale + 'px');
  el.style.backgroundImage = b.image;
  el.style.backgroundSize = sc(b.size);
  el.style.backgroundPosition = sc(b.position);
  return b;
}
