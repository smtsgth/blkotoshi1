-- | ルール説明の実演（Blk.Demo）の台本：始めの盤面、置くブロック、項目ごとの進み方と説明の文、時間と見た目の値。
-- | 本物のエンジンで動くので、消える行や送る段数はルールのとおりになる。盤面は項目の間も続いている（前の項目の終わりが、次の項目の始め）
module Blk.Data.Demo where

import Prelude

-- | どちらの盤面か（左があなた、右が相手）
data Side = You | Foe

derive instance eqSide :: Eq Side

-- | 盤面の注目してもらう所。Cells：マスの範囲（x y 横 縦）、Bar：左端のおじゃまの予告（帯と段数の札）
data Spot = Cells Side Int Int Int Int | Bar Side

-- | 枠で囲む所と、その吹き出し（"\n" で改行。空なら枠だけ）
type Mark = { spot :: Spot, text :: String }

-- | 台本の1つ。
-- | Put：ブロックを置く（時計回りに回す数と、置く x。x はブロックの座標の左端なので、形の左に空きがある向きでは負にもなる）、
-- | Look：枠と吹き出しを見せる（時間ms）、Wait：間を置く(ms)、
-- | Shot：送ったおじゃまが飛ぶ（送った側と段数。Put のあとに自動で入るので、台本には書かない）、
-- | Ready：「遅れ」の時間が過ぎる、Rush：全員におじゃま（段数。「遅れ」なしで、次に消せないとせり上がる）
data Cue
  = Put Side Int Int
  | Look (Array Mark) Number
  | Wait Number
  | Shot Side Int
  | Ready Side
  | Rush Int

-- | 説明の1項目：見出し・説明・台本
type Item = { title :: String, text :: String, cues :: Array Cue }

-- | 盤面の大きさ、連続の倍率（説明しやすいように 1。設定の初期値とは違う）、「遅れ」（ms。Ready で過ぎたことにするので、とても長くしておく）
demoRule :: { cols :: Int, rows :: Int, comboRate :: Number, delay :: Number }
demoRule = { cols: 6, rows: 14, comboRate: 1.0, delay: 1.0e6 }

-- | 始めの盤面（積んである段だけを上から順に。文字はブロックの種類、"." は空き）、出てくるブロックの順番、乱数の種（せり上がる段の空きの位置が決まる）
start :: { you :: { board :: Array String, kinds :: Array String, seed :: Int }, foe :: { board :: Array String, kinds :: Array String, seed :: Int } }
start =
  { you:
      { board: [ "JLLL..", "JJJL..", "ZZSS..", "LZZS..", "LSSO..", "LLOO..", "STTT..", "SSTJ.." ]
      , kinds: [ "L", "I", "I", "O", "I", "I", "I", "S", "T" ], seed: 7 }
  , foe:
      { board: [ "..IIII", "..LLLJ", "..LOOJ", "..TOOJ", "J.TTZZ" ]
      , kinds: [ "O", "O", "O", "I", "O", "T" ], seed: 11 }
  }

-- | 説明の項目（この順に、続けて見せる）。盤面は次の項目へ引きつぐので、1手でも変えたら、後ろの項目の枠の位置や段数も見直す
items :: Array Item
items =
  [ -- あと2マスで横一列がそろう盤面から始めて、1手で消す
    { title: "横一列をそろえると消える"
    , text: "ブロックを置いて、横一列をそろえると消えます。上に積んだ分は、消えた段だけ下がります。"
    , cues:
        [ Look [ { spot: Cells You 4 13 2 1, text: "ここをうめると\n一列そろう" } ] 2200.0
        , Put You 1 3
        , Look [ { spot: Cells You 0 7 6 7, text: "一列消えて、\n1段下がった" } ] 2000.0
        ]
    }
  -- 1手目で2列そろう形を作り、2手目で2列まとめて消して、相手に1段送る
  , { title: "2列以上でおじゃまを送る"
    , text: "2列以上をまとめて消すと、ほかの誰か1人の下から、ブロック（おじゃま）がせり上がります。"
    , cues:
        [ Put You 0 0
        , Look [ { spot: Cells You 5 12 1 2, text: "2列まとめて\n消すと…" } ] 1900.0
        , Put You 1 3
        , Ready Foe
        , Look [ { spot: Bar Foe, text: "おじゃまの予告\n（数字は段数）" } ] 2400.0
        , Put Foe 0 3
        , Look [ { spot: Cells Foe 0 13 6 1, text: "下から1段\nせり上がった" } ] 2200.0
        ]
    }
  -- 相手が先に2列消して、こちらに送ってくる。遅れが過ぎた（Ready）あと、せり上がる前に2列消して打ち消す
  , { title: "おじゃまは打ち消せる"
    , text: "せり上がる前にブロックを消すと、受け取ったおじゃまを打ち消せます。「遅れ」の間は、まだせり上がりません。"
    , cues:
        [ Put Foe 0 (-1)
        , Look [ { spot: Bar You, text: "うすい帯：遅れの間は\nまだせり上がらない" } ] 2400.0
        , Put You 0 0
        , Ready You
        , Look [ { spot: Bar You, text: "こい帯：次に消せないと\nせり上がる" } ] 2400.0
        , Look [ { spot: Cells You 4 12 1 2, text: "その前に\n2列消すと…" } ] 1900.0
        , Put You 1 2
        , Look [ { spot: Cells You 0 12 1 2, text: "帯が消えた！\n打ち消し成功" } ] 2200.0
        ]
    }
  -- 前の項目の最後の手から数えて、2回・3回と続けて消す。送る段数が増えるのを、相手の帯の数字で見せる
  , { title: "連続で消すと多く送れる"
    , text: "続けて置いたブロックで消していくと、送る段数が増えます。増え方は「おじゃまの設定」の倍率で変わります。"
    , cues:
        [ Put You 1 3
        , Look [ { spot: Bar Foe, text: "2連続：2段\n（2列で1＋連続で1）" } ] 2400.0
        , Put You 1 2
        , Look [ { spot: Bar Foe, text: "3連続：3段追加\n（2列で1＋連続で2）" } ] 2400.0
        , Ready Foe
        , Put Foe 0 1
        , Look [ { spot: Cells Foe 0 9 6 5, text: "合わせて5段\nせり上がった" } ] 2200.0
        ]
    }
  -- 全員に1段（Rush）。それぞれ次の1手を置いたときに、せり上がる
  , { title: "長引くと、全員にせり上がる"
    , text: "対戦が長引くと、全員に自動でせり上がりが始まります。始まる時間と間隔は「おじゃまの設定」で変えられます。"
    , cues:
        [ Rush 1
        , Look [ { spot: Bar You, text: "全員に1段" }, { spot: Bar Foe, text: "全員に1段" } ] 2200.0
        , Put You 0 2
        , Put Foe 1 (-2)
        , Look [ { spot: Cells You 0 13 6 1, text: "せり上がった" }, { spot: Cells Foe 0 13 6 1, text: "せり上がった" } ] 2200.0
        ]
    }
  -- 相手の盤面は、ここまでのおじゃまで、ほとんど上まで積み上がっている。出る場所をふさぐ1手で負けになる
  , { title: "出せなくなったら負け"
    , text: "積み上がって、新しいブロックが出せなくなったら負けです。最後まで残った人が勝ちです。"
    , cues:
        [ Look [ { spot: Cells Foe 1 0 4 2, text: "新しいブロックが\n出る場所" } ] 2200.0
        , Put Foe 0 1
        , Look [ { spot: Cells Foe 1 0 4 2, text: "ふさがって\n出せない：負け" } ] 2400.0
        , Look [ { spot: Cells You 0 0 6 14, text: "最後まで残った\nあなたの勝ち！" } ] 2600.0
        ]
    }
  ]

-- | 動きの時間(ms)：置く前の間、回す・横へ動かす1回、1段落ちる、着いてから固定するまで、固定したあと（消える演出）、
-- | おじゃまが飛ぶ、項目が変わるときの間、1フレームで進める上限（これだけは実際の時間）。
-- | 実際の長さは、speeds の base と選んだ速さで割ったものになる（台本の Look・Wait の時間も同じ）
pace :: { ready :: Number, step :: Number, fall :: Number, land :: Number, after :: Number, shot :: Number, item :: Number, frame :: Number }
pace = { ready: 350.0, step: 170.0, fall: 45.0, land: 160.0, after: 650.0, shot: 750.0, item: 500.0, frame: 50.0 }

-- | 選べる速さ（list。倍）、初めの速さ（def）、×1 のときに時間を進める倍率（base）
speeds :: { base :: Number, list :: Array Number, def :: Number }
speeds = { base: 2.0, list: [ 0.5, 0.75, 1.0, 1.5, 2.0, 3.0 ], def: 1.0 }

-- | 配置：盤面の間（マス）、1マスの上限(px)、名前と盤面を合わせた高さの上限（画面の高さとの比。横向きでも、下のボタンまで入るように）、盤面の上の名前の欄の高さ(px)と文字(px)、
-- | edge：盤面の左右と下の余白（端の枠が切れないように。px）
place :: { edge :: Number, gap :: Number, maxCell :: Number, tall :: Number, head :: Number, name :: Number }
place = { edge: 7.0, gap: 2.4, maxCell: 24.0, tall: 0.7, head: 26.0, name: 15.0 }

-- | 枠と吹き出し(px)：枠の太さ・外側の縁の太さ・角の丸み・外へ広げる量（grow）、おじゃまの帯の枠を広げる量（barGrow。細い帯が縁に隠れないように）、点滅の速さ（ms で1周。選んだ速さによらない）と薄いときの濃さ、
-- | 吹き出しの文字・行の高さ・左右と上下の余白・枠との間（三角の高さも同じ）・三角の幅の半分・角の丸み
markLook ::
  { line :: Number, edge :: Number, round :: Number, grow :: Number, barGrow :: Number, beat :: Number, dim :: Number
  , font :: Number, row :: Number, padX :: Number, padY :: Number, tail :: Number, tailHalf :: Number, corner :: Number }
markLook =
  { line: 3.0, edge: 6.0, round: 5.0, grow: 2.0, barGrow: 4.0, beat: 900.0, dim: 0.55
  , font: 14.0, row: 19.0, padX: 9.0, padY: 6.0, tail: 9.0, tailHalf: 7.2, corner: 9.0 }

-- | 飛ぶおじゃま：玉の半径と、文字の大きさ・山なりの高さ（マス）、尾の玉の数と間隔（進み具合 0〜1）、
-- | 尾の濃さ（いちばん前の玉の alpha 倍から、うしろほど薄く）と大きさ（いちばんうしろの min 倍から、前ほど大きく）
shotBall :: { size :: Number, text :: Number, arc :: Number, tail :: Int, gap :: Number, alpha :: Number, min :: Number }
shotBall = { size: 0.85, text: 0.95, arc: 4.0, tail: 6, gap: 0.035, alpha: 0.5, min: 0.4 }
