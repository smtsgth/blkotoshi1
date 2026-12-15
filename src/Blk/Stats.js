// 日時の表示 12/05 09:03（端末の時刻で）
export const fmtDate = t => {
  const d = new Date(t), p = n => String(n).padStart(2, '0');
  return `${d.getMonth() + 1}/${p(d.getDate())} ${p(d.getHours())}:${p(d.getMinutes())}`;
};
