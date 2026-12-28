"""画面で使う文字だけの、なめらかに見えるフォント（fonts/*.woff2）を作る。

使い方: python3 tools/mkfont.py 500の元.ttf 800の元.ttf   （要 pip install fonttools brotli）
元のファイルは Google Fonts の「M PLUS Rounded 1c」（太さ 500 と 800）の全部入りの TTF（取り方は docs/HISTORY.md の「文字のフォントを直して自分で配り…」）。

Google が配るものは gasp 表（なめらかにする方法の指定）に「縦方向もなめらかに」が無い。Windows の Firefox で
文字がギザギザに見えるのはこのためと考えられるので、その指定を足す。ここに無い文字は、ブラウザが Google の
フォントから出す（それにも無い記号は端末のフォントから。作るときに、その文字を書き出す）。
画面に出す文字を増やしたら作り直す（作り直さなくても表示はされるが、その文字だけギザギザになる）。
"""
import re
import sys
from pathlib import Path

from fontTools import subset
from fontTools.ttLib import TTFont, newTable
from fontTools.ttLib.tables.ttProgram import Program

root = Path(__file__).resolve().parent.parent


def used_chars():
    """英数字・かな・よく使う記号の全部と、画面に出す文字（index.html・src/Blk/・CSS の content の、注釈を除いたところ）"""
    # 画面に出る文字を集める（注釈の中の字は要らないので除く。重みの数だけの NetInit も飛ばす）
    text = re.sub(r"<!--.*?-->", "", (root / "index.html").read_text("utf-8"), flags=re.S)
    for f in sorted((root / "src/Blk").rglob("*.purs")):
        if f.name != "NetInit.purs":
            text += re.sub(r"(^|\s)--.*", "", f.read_text("utf-8"))
    text += "".join(re.findall(r'content: "([^"]*)"', (root / "css/style.css").read_text("utf-8")))
    # いつも入れておく範囲：英数字、アクセント付きの字、句読点などの記号、かっこ、かな、全角の英数字
    ranges = [(0x20, 0x7E), (0xA0, 0xFF), (0x2010, 0x2027), (0x3000, 0x3015), (0x3041, 0x30FF), (0xFF01, 0xFF5E)]
    return {ord(c) for c in text if c >= " "} | {c for a, b in ranges for c in range(a, b + 1)}


def make(src, weight, chars):
    font = TTFont(src)
    have = set(font.getBestCmap())
    opts = subset.Options()
    opts.hinting = False  # 補正の命令のための表を外す（字ごとの命令は、もとから入っていない）
    s = subset.Subsetter(opts)
    s.populate(unicodes=chars & have)
    s.subset(font)
    gasp = newTable("gasp")
    gasp.version = 1
    gasp.gaspRange = {0xFFFF: 0x000F}  # どの大きさでも、縦横ともなめらかに
    font["gasp"] = gasp
    prep = newTable("prep")  # 細い線が途切れないようにする、補正の命令が無いフォントの決まった書き方
    prep.program = Program()
    prep.program.fromAssembly(["PUSHW[]", "511", "SCANCTRL[]", "PUSHB[]", "4", "SCANTYPE[]"])
    font["prep"] = prep
    font.flavor = "woff2"
    out = root / "fonts" / f"rounded-{weight}.woff2"
    out.parent.mkdir(exist_ok=True)
    font.save(out)
    print(out.name, f"{out.stat().st_size / 1024:.0f}KB", len(chars & have), "字")
    print("  元のフォントに無い文字:", "".join(chr(c) for c in sorted(chars - have) if c > 0x2FF) or "なし")


if __name__ == "__main__":
    chars = used_chars()
    make(sys.argv[1], 500, chars)
    make(sys.argv[2], 800, chars)
