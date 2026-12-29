# CPL の Lean 形式化計画

対象: Tatsuya Hagino, *A Categorical Programming Language*, PhD Thesis, Edinburgh, 1987（ローカル専用: `docs/paper/cpl.pdf`、`scripts/paper/build.sh` で arXiv の TeX ソースから生成）

方針: 圏論の基礎は **Mathlib**（`CategoryTheory` など）を使う（2026-12-08 に決定。経緯は §5.1）。CPL 固有の部分（CSL・CDT・CPL）は自前で形式化する。

---

## 1. 論文の構成と形式化の対象

| 章 | 内容 | 形式化の主対象 |
|---|---|---|
| 2 CSL | 変性 (variance) と混合変性関手の計算、CSL シグネチャ／構造／式／条件付き等式、自由圏 | Prop 2.1.4–2.1.18、Def 2.4.5（型付け）、Prop 2.4.7、Def 2.4.10（表示）、**Thm 2.6.9（始構造）** |
| 3 CDT | F,G-dialgebra、Left/Right、CDT 宣言、CSL 理論拡大としての意味論、例、存在定理 | Prop 3.1.4、**Prop 3.1.5**、Def 3.2.2（変性計算）、Def 3.4.1、Prop 3.4.4、Prop 3.3.2/3.3.8/3.3.9、Thm 3.5.2/3.5.5（任意） |
| 4 CPL | 計算可能な宣言、正準元、簡約規則 (⇒, ⇝)、健全性、正規化（Tait の方法）、計算可能対象の性質、FULL 簡約 | Def 4.1.3–4.1.7、Prop 4.1.4、**Thm 4.3.1（well-definedness）**、Prop 4.3.4、**Thm 4.3.2（正規化）**、Cor 4.3.3、Thm 4.4.1–4.4.3、Thm 4.5.4 |
| 5 応用 | 実装、型付きλ計算への埋め込み、ML | 5.2 は発展課題（任意） |

中心となる定理は次の 4 つで、これらに至る道筋を主線とする。

1. **Thm 2.6.9**: 任意の CSL 理論に始 CSL 構造（自由圏）が存在する。
2. **Prop 3.1.5 / 3.4.4**: Left/Right は随伴を一般化し、CDT 宣言のモデルでは宣言された関手が Left[F,G]/Right[F,G] になる。
3. **Thm 4.3.1**: 簡約 ⟨e,c⟩ ⇒ c′ の結果は正準元で、理論の中で e∘c = c′ が成り立つ（健全性）。
4. **Thm 4.3.2 / Cor 4.3.3**: 任意の元は正準元に簡約される（正規化。全プログラムが停止する）。

---

## 2. 全体の設計方針

### 2.1 ディレクトリ構成

Phase 3 までに作ったファイルと、第 4 章の予定。（予定）と書いたものはまだない。

```
lean/
  PLAN.md               この文書
  CLAUDE.md             Claude Code 向けの作業規約
  lakefile.toml, lean-toolchain
  CPL.lean              ルート（全モジュールを import）
  CPL/
    Category/           Mathlib にない圏論の補助
      VarianceCat.lean    C^v（C^⊤ = 恒等射だけの圏、C^⊥ = 一点圏）と埋め込み e_{u,v}
      VarianceHom.lean    C の射と C^v の射の変換（VarCat.ofHom など）、変性ごとの HEq 補題
      HEq.lean            射の HEq に関する汎用の補題
      CCC.lean            Mathlib の CCC での評価射と β 規則
      Adamek.lean         ω-鎖の余極限による始代数、ω-鎖の極限による終余代数（Prop 3.5.1 と双対、3g-2）
      Transfinite.lean    超限の始鎖（脚注 10）: 収束すれば始代数、鎖の存在（3g-4）
    CSL/                第 2 章
      Variance.lean       Var, •, ⊑, ⊔（Def 2.1.1–2.1.7）、射の向き Var.src/tgt
      MixedFunctor.lean, MixedFunctorLaws.lean  混合変性関手とその合成則（2.1）
      FExp.lean           関手式の構文・代入・変性計算
      Signature.lean      シグネチャとその射（2.2）
      Structure.lean      構造とその射（2.3）
      Exp.lean            注釈付き式・型付け・代入（2.4）
      Denotation.lean, DenotationSubst.lean  表示（Def 2.4.10）と代入
      Sentence.lean       条件付き等式と充足（2.5）
      FreeCat.lean, FreeSound.lean, FreeStruct.lean, FreeModel.lean, FreeInitial.lean
                          自由圏と始性（2.6）
      Rename.lean, Reduct.lean  シグネチャの射に沿った翻訳、reduct と充足条件
      MapExp.lean, MapExpDen.lean  E[e⃗] とその表示
      Unify.lean          関手式の最汎単一化子（Prop 2.4.4、方程式系に対して）
      Inference.lean      注釈なし式の主型（Prop 2.4.8）
    CDT/                第 3 章
      Dialgebra.lean      DAlg(F,G), Left/Right（3.1）
      Adjoint.lean        随伴との対応（Prop 3.1.5）
      Decl.lean           CDT 宣言・シグネチャ拡大・変性計算（3.2）
      TheoryEq.lean       LEQ/LCEQ, REQ/RCEQ（Def 3.4.1）
      TheoryFEQ.lean      LFEQ/RFEQ（Def 3.4.1）
      Theory.lean         理論拡大と宣言列の理論（Def 3.4.1, 3.4.3）
      SemanticsArgs.lean  F⃗, G⃗ の引数関手と E[x/L] の表示（Prop 3.4.4 の準備）
      SemanticsInitial.lean 各 A⃗ での始・終 dialgebra（Prop 3.4.4、対象）
      Semantics.lean      モデルでは ξL = Left[F⃗, G⃗]（Prop 3.4.4、関手）
      SemanticsSeq.lean   Prop 3.4.4 を宣言列の各宣言に適用
      Library.lean        Fig 3.1 の標準宣言（3.3）
      Universal.lean      射影型・注入型の宣言の普遍性（3.3.1, 3.3.2）
      UniversalNat.lean   射影・注入の自然性（Prop 3.4.4 の関手部分から）
      LibrarySem.lean     モデルで 1, 0, prod, coprod が終・始対象、積、余積になること
      NNO.lean            NNO と原始再帰（3.3.4, Prop 3.3.2）
      ListAdjoint.lean    list とその随伴（3.3.5, Prop 3.3.8, 3.3.9）
      ExistenceAdj.lean   随伴があるとき DAlg ≌ 代数の圏、始代数・終余代数から Left/Right（3.5、3g-1）
      Existence.lean      ω-余極限・ω-極限による Left/Right の存在（Thm 3.5.2, 3.5.5, Ex 3.5.6、3g-3）
      DynList.lean        dyn′(I, O) ≅ exp(list(I), O)（Ex 3.5.6、3g-5）
    （CSL/FreeMapE.lean: 自由圏での E[e⃗] の関手性と、型を明示しない ≡ である Eqv）
    Examples/           論文の例の確認（FunctorialCalculus, CCC, CCCTheory, CDTDecl, Computable, Element, Reduction, Eval, Normalization, DomainEq, Full, SetModel, SetModelConat, SetModelList, SetModelExp（集合モデル、3f）, LibraryCCC（モデルを CCC として））
    Prog/               第 4 章（名前空間 CPL.CPL を避けるため CPL/Prog とした。定義は CPL.FExp, CPL.Decl などに置く）
      Computable.lean     productive / computable 宣言（4.1.5, 4.1.6）
      Entry.lean          宣言列のエントリと記号の分類
      Element.lean        元・正準元（4.1.1, 4.1.3, 4.3.4）
      Reduction.lean      簡約規則 ⇒ と ⇝（4.1.7）
      ReductionDet.lean   簡約の決定性
      Eval.lean           燃料付きの実行可能な評価器と健全性（5.1、4h-1）
      Show.lean           基底式の表示（評価結果を読むため）
      MapExpLemmas.lean   E[e⃗] と rename・subst・bind の可換性、出現と変性
      EntryTheory.lean    エントリの等式が宣言列の理論に入ること、productivity の対応
      EntryEq.lean        自由圏での LEQ/REQ/RCEQ/LFEQ/RFEQ の例
      REQC.lean           Prop 4.1.4
      SoundnessRules.lean Thm 4.3.1 の各規則（R-NAT-F 以外）
      SoundnessNatF.lean  Thm 4.3.1 の R-NAT-F
      Soundness.lean      Thm 4.3.1
      Interp.lean         簡約系 RedSys（LAZY は DeclSeq.lazy）、F̃（Def 4.3.5、Knaster–Tarski）、Ẽ、Ω（Def 4.3.6）
                          （4.3 節の構成は RedSys について一般に示し、LAZY と FULL で共有する）
      NormBasic.lean      calculable（Def 4.3.7）、変性ごとの集合の関係、エントリの性質 GoodAt
      NormExp.lean        関手式についての単調性・Prop 4.3.9・成分の取り出し・⇝ の存在
      NormEntry.lean      エントリの F̃ の単調性と Prop 4.3.9
      NormProd.lean       productive な関手の F̃ の性質（Lemma 4.3.13, 4.3.15 のため）
      NormGood.lean       宣言の順序に関する帰納法（全エントリが GoodAt）
      Normalization.lean  Lemma 4.3.10–4.3.15, Thm 4.3.16, Cor 4.3.17, Thm 4.3.2, Cor 4.3.3
      DomainEq.lean       Thm 4.4.1, 4.4.2（始代数・終余代数）
      ProductiveIso.lean  Thm 4.4.3（productive な関手は積）
      Full.lean           無条件な正準元と FULL 簡約（Def 4.5.1, 4.5.2）
      FullSound.lean      FULL の健全性と Prop 4.5.3
      FullDet.lean        FULL の逆転補題と決定性
      FNormBasic.lean, FNormEntry.lean, FNormProd.lean
                          簡約系としての FULL（`DeclSeq.full`）と、右対象の簡約に依存する部分
      FNormalization.lean Thm 4.5.4
      Eval.lean           実行可能な評価器（任意）
  docs/
    paper-map.md        論文の定義・定理番号 ↔ Lean の名前の対応表
    deviations.md       論文との相違・論文の穴とその対処の記録
```

### 2.2 前提とする公理と依存

- Lean のツールチェインは **stable** を使い、`lean-toolchain` で固定する。
- 依存ライブラリ: **Mathlib**（Lean と同じバージョンのリリースタグを `lakefile.toml` で固定）。Batteries は Mathlib の依存として入る。
- バージョンは週次の自動更新（`.github/workflows/lean-bump.yaml`、`docs/auto-bump.md`）で上がるので、この文書には書かない。現在のバージョンは `lean-toolchain` と `lakefile.toml` を参照。
- 使ってよい標準公理は `propext`, `Quot.sound`, `Classical.choice`（確定）。自由圏の構成には `Quot` が要り、関手の等式には `funext` が要る。
- マイルストーンを閉じる時点では `sorry` を残さない。定理ごとに `#print axioms` で確認する。

### 2.3 早めに決めるべき表現上の設計判断

Lean で形式化するときに難しくなるのは、主に依存型まわりの「型の等式による transport」。Phase 1〜2 の最初に小さなスパイク（試作）を作って決める。

1. **変数の表現**: 関手式 `λ(X1..Xn).E` は de Bruijn（`Fin n` 変数）で `FExp Γ n` とする。論文の「変数の付け替えを無視した等価 ≡」が構文上の等号になる。

2. **混合変性関手の表現**（2.1）: 論文は `C^{v1} × … × C^{vn} → C`（C^⊤ は離散圏、C^⊥ は一点圏）と定義している。忠実に `Cat` 上の作用として作ると、関手の等式（Prop 2.1.10, 2.1.16）で HEq や eqToHom が多発する。案:
   - (A) 忠実版: 変性ごとの圏 C^v を作り、n 項積圏からの関手とする。
   - (B) 実用版: 「変性 v の射族」`VHom v A B`（+ なら A→B、− なら B→A、⊤ なら A = B、⊥ なら自明）を使って、混合変性関手を「対象写像 + 射族上の写像 + 法則」として直接定義する。⊥ の引数への非依存性は法則として課す。

   **決定（Phase 1 のスパイクの結果）**: (A) を採用し、次の工夫で transport を避ける。
   - C^v を `VarCat C v` という 1 つの型族で作る。対象は C^⊥ だけ `PUnit`、ほかは C と同じ型。射は `VHom C v`（+ なら X⟶Y、− なら Y⟶X、⊤ なら X = Y、⊥ なら自明）。hom の universe がそろうので、`Fin n` で添字付けた族が Mathlib の `Pi` 圏になり、混合変性関手は `(∀ i, VarCat C (vs i)) ⥤ C` という普通の Mathlib の関手になる（`MixedFunctor`）。
   - 合成 `MixedFunctor.comp F G w h`（Def 2.1.14）は、変性を型の中で計算せず、**目標の変性 w（`u ᵥ* V ≤ w`）を引数に取る**。Def 2.1.13 の強制は各引数（`argFunctor`）に組み込む。`VarCat C (u • v)` と `VarCat C (v • u)` のような型の食い違いが出ず、変性の代数は `≤` の証明の中だけで使われる。関手式の解釈 `FExp.interp ξ K` は論文どおり K 自身の変性での関手。
   - 確認済み: Example 2.1.17 の変性計算が `decide` で通る。型の圏で λ(X,Y).exp(prod(X,Y),X) の (A,B) での値が定義上 `A × B → A` になる。
   - 2c の結果: Prop 2.1.16, 2.1.18 は関手の等式として証明できた。方法: (1) 変性 1 つについての関手の等式（`embed_comp`, `embed_negF`, `negF_negF` など）を、変性の変数で場合分けして `rfl` で示す。(2) それを `Functor.pi` / `Functor.pi'` に `congrArg` で持ち上げる。(3) ⊤ の場合は、射が等式だけの圏からの関手は対象で決まる（`ext_of_discrete`）ことを使う。`− • − • v = v` のように定義上は成り立たない変性の等式には、恒等関手になる埋め込み `e_{v,v'}` をはさむ。

3. **注釈付き式と型付け**（2.4）: 
   - (A) 内在的型付け `AExp ρ K L`: 表示がそのまま定義できる。ただし `K[Ks][Ls] = K[Ks[Ls]]` が命題的等式でしかないため、代入 e[K1..Kn] でキャストが出る。
   - (B) 外在的型付け: 生の構文と、`Type` に値をとる型付け導出を分ける。表示は導出に関する再帰で定義し、「型付けの一意性」と「導出の無関係性」を補題として示す。

   推奨: 第 2 章は (B)（論文の書き方にも近い）。第 4 章は「ground（変数なし）の内在的型付き項」を使い、両者の橋渡しを一度だけ証明する。

   **決定（2d・2e のスパイクの結果）**: 第 2 章は (B) を採用する。
   - `AExp S V l` は注釈の変数の数 `l` で添字付けた生の構文。型付け `AExp.HasType ρ e K L` は `Prop` の帰納型。
   - 型は構文から計算できる（`AExp.type`）。型付けできれば型はそれに一致する（`HasType.eq_type`）ので、型は一意。導出の無関係性は `Prop` なので自動的に成り立つ。
   - Prop 2.4.7 は、`FExp.subst_subst` で型を書き換えるだけでキャストなしに証明できた。
   - 表示（2f）は、式に関する再帰で、型付けの証明を引数に取って定義する。合成の中間の型は `AExp.type` から取る。`eqToHom` が出るのは、Prop 2.1.18 を使う自然変換・分解子・関手の場合だけ（対象についての `FExp.obj_subst`, `FExp.obj_app`）。スクラッチで定義が通ることを確認済み。
   - **2f の結果**: 表示 `AExp.den` は、任意の型 `K → L` とその型付けを引数に取る形にした（`den ξ ω A e K L h`）。合成の中間の型だけを `AExp.type` から取り、他の場合は型付けの反転補題（`HasType.nt_inv` など）で型を書き換える。こうすると、定義 2.4.10 の 6 つの節は、任意の型付けについての等式（`den_comp` など）として述べられる。

4. **シグネチャの表現**: Γ は `List Var → Type`、Δ は `(n : ℕ) → FExp Γ n → FExp Γ n → Type`、Ψ は「前提の型の列と結論の型」で添字付けた `Type` にする。CDT 宣言の列は、シグネチャを `Option`／`Sum` で一段ずつ拡大する関数で表す。Γ の中で宣言順序を保ちたいので、テレスコープ（帰納型の「宣言の文脈」）にすることも検討する。

   **決定（2d）**: Γ は論文どおり変性の列で添字付けた集合 `FSig.Sym k v`（`v : Fin k → Var`）。記号の写像や割り当て ξ が変性を型のレベルで保つので、構造の制限（reduct）でキャストが出ない。Δ と Ψ は変数の数（と前提の数）で添字付けた記号の型と、定義域・値域を返す関数にする（`deviations.md` D3）。こうすると CSig の射の合成にキャストが出ない。CDT 宣言によるシグネチャの拡大は 3b で決める。

5. **正規化証明の不動点**（4.3）: 論文は L̃_β, R̃_β を順序数で反復しているが、`Set` 上の Knaster–Tarski の最小／最大不動点（`⋂`/`⋃` による定義）で置き換える。順序数は不要。

### 2.4 参照実装

リポジトリ内の Haskell 実装（`../src/`）を仕様の参照に使う。`Variance.hs`, `FE.hs`, `Typing.hs`, `Subst.hs`, `Simp.hs` が、それぞれ変性、関手式、型推論、単一化、簡約に対応する。特に第 4 章の簡約規則の具体的な扱いや、論文が「一般の場合も明らか」と省略している部分の確認に使う。

---

## 3. フェーズ別計画

規模の目安: S = 数セッション、M = 十数セッション、L = それ以上（Claude Code のセッション単位）。

### Phase 0: 準備（S）

- [x] Lean プロジェクトを作り、`lean-toolchain` を `leanprover/lean4:v4.36.0` に、Mathlib を `v4.36.0` に固定する。
- [x] `lean/CLAUDE.md` に作業規約を書く（§4）。
- [x] 論文を章ごとのテキストに分けて `lean/docs/paper/` に置き、番号付きの定義・定理の索引 `INDEX.md` を作る（Claude Code が毎回 PDF を読まずに済むように）。**ローカル専用**で、`.gitignore` 済み。数式や図は崩れているので、必要なら PDF の該当ページを見る。
- [x] `docs/paper-map.md` と `docs/deviations.md` のひな形を作る（論文の穴の候補を `deviations.md` に記載済み）。
- [x] GitHub Actions に `lake build` のジョブを追加する（`.github/workflows/lean.yaml`。`sorry` の検査と、lean-action の axiom-audit による公理の検査も行う。master へのマージ準備で追加）。

### Phase 1: 圏論の基礎（S）

Mathlib の `CategoryTheory` を使うので、自作するのは Mathlib にない部分だけ。

- Mathlib から使うもの: `Category`, `Functor`, `NatTrans`, `Iso`, `eqToHom`, `Opposite`, 積圏、`Discrete`, `IsInitial`/`IsTerminal`, `Adjunction`（`Adjunction.mkOfHomEquiv`）, `Type` の圏、`OrderHom.lfp`/`gfp`
- [x] 自作するもの: 変性 v による圏 C^v（`VarCat`）、埋め込み e_{u,v}（Prop 2.1.7）、C^+ ≌ C と C^− ≌ Cᵒᵖ。n 項積圏は Mathlib の `Pi` 圏を使う
- [x] 設計判断 §2.3-2（混合変性関手の表現）のスパイク（結果は §2.3-2）
- [x] factorizer 形式の随伴（hom 同型 ψ）と Mathlib の `Adjunction` の対応（3a の `CDT/Adjoint.lean` で `Adjunction.mkOfHomEquiv` を使って作った）

**完了条件**: Phase 3a の Prop 3.1.4/3.1.5 が書けるだけの道具がそろう。

### Phase 2: Categorical Specification Language（L）

| ステップ | 内容 | 論文 |
|---|---|---|
| 2a ✅ | `Var`, `•`, `⊑`, `⊔`。可換モノイドと半環の法則（`decide` で証明） | Def 2.1.1–2.1.7, 脚注 1 |
| 2b ✅ | 関手式 `FExp`、同時代入、変性（varity）の計算と、代入との整合（行列積の性質） | 2.1 後半 |
| 2c ✅ | 混合変性関手、強制 `F|_{v…}`、合成 `F[G1..Gn]`、結合性、関手式の解釈、代入補題 | Def 2.1.8–2.1.14, Lemma 2.1.15, **Prop 2.1.16, 2.1.18** |
| 2d ✅ | シグネチャとその射、圏 CSig、構造とその射、圏 CMod。多ソート等式シグネチャの埋め込み | Def 2.2.1–2.3.4, Prop 2.2.3 |
| 2e ✅ | 注釈付き式、型付け規則、注釈の代入による型の保存 | Def 2.4.1, 2.4.5, 2.4.6, **Prop 2.4.7** |
| 2f ✅ | 表示 ξe と、その well-definedness | **Def 2.4.10** |
| 2g ✅ | 条件付き等式、充足関係。例: CCC の CSL 理論 | Def 2.5.1, 2.5.2, Ex 2.5.3 |
| 2h ✅ | 自由圏 ⟨C, ξ⟩ と始性 | Def 2.6.1–2.6.7, Prop 2.6.6, 2.6.8, **Thm 2.6.9** |
| 2i ✅ | 注釈なし式の最汎単一化子と主型。存在の証明のみで、実行可能なアルゴリズムは定義していない。文脈 ρ も推論し、部分式で共有される射変数の型を単一化する（deviations.md D20） | Prop 2.4.4, 2.4.8 |

**注意（論文の穴の候補）**: Def 2.6.5 の同値関係 ≡ には関手則 F(I) = I や F(e∘e′) = F(e)∘F(e′) が含まれていない。そのため一般の CSL 理論では、Prop 2.6.8 の「ξF が関手である」が成り立たない可能性がある。対処の候補は 2 つ。(i) ≡ に関手則を加える。(ii) Θ が関手則を含むことを仮定する。CDT 由来の理論では、LFEQ/RFEQ と一意性から関手則が導けるはずなので、(ii) でも第 3・4 章には影響しない。どちらにするかは `deviations.md` に記録する。2.6 節の「Γ は free-variant な関手を含まない」という仮定も同様に記録する。→ (i) を採用し、合成の結合律も加えた（`deviations.md` D8）。自由変性の仮定は `FSig.NoFree` として明示した（D9）。

**完了条件**: Thm 2.6.9 が `sorry` なしで証明できている。

### Phase 3: Categorical Data Types（M〜L）

| ステップ | 内容 | 論文 |
|---|---|---|
| 3a ✅ | F,G-dialgebra の圏、Left/Right、Left の関手性、随伴との対応 | Def 3.1.1–3.1.3, **Prop 3.1.4, 3.1.5** |
| 3b ✅ | CDT 宣言の構文、変性の制約（F は共変か free）、宣言された関手の変性計算 (∗)(∗∗)、シグネチャ拡大 | **Def 3.2.2** |
| 3c-1 ✅ | 理論拡大（LEQ_i, LCEQ, LFEQ / REQ_i, RCEQ, RFEQ）、宣言列の理論と自由構造。準備として、シグネチャの射による式・等式の翻訳と E[e⃗]（`FExp.mapE`）の型付け | **Def 3.4.1, 3.4.3**, Ex 3.4.2 |
| 3c-2 ✅ | モデルでは ξL = Left[F⃗, G⃗]（ξ(E[e⃗]) が関手 ξE の作用であること、始 dialgebra であること、関手としての一致） | **Prop 3.4.4** |
| 3c-3 ✅ | 構造の reduct（シグネチャの射に沿った制限）と充足条件 `ξ'|σ ⊨ φ ↔ ξ' ⊨ σφ`。これで Prop 3.4.4 を宣言列の各宣言に適用できる（3c-2 は宣言 1 つの拡大について述べている） | Prop 3.4.4（宣言列への適用） |
| 3d ✅ | 標準宣言のライブラリ（Fig 3.1）を空シグネチャからの宣言列として定義。モデルでは 1 が終対象、0 が始対象、prod が積、coprod が余積（射影型・注入型の宣言の普遍性 `DeclSem.right_proj_universal` / `left_inj_universal`）。exp の指数の性質は Prop 3.4.4 そのもの（ξexp(A, B) は DAlg(ξprod(·, A), B) の終対象） | Fig 3.1, 3.3.1–3.3.3 |
| 3e ✅ | NNO を持つ CCC の原始再帰（規則 8 の解の存在と一意性、定義 3.3.1、add）、ladjlist の自明性（始対象になる）、radjlist による退化（すべての対象が同型）。Mathlib の CCC（`CartesianMonoidalCategory` + `MonoidalClosed`）の上で、nat/list/ladjlist/radjlist の普遍性を構造体として述べた | Prop 3.3.2, 3.3.8, **3.3.9** |
| 3f-1 ✅ | 集合モデル（自然性の不要な部分）: Type 上の任意のモデルで 1 は一点、0 は空、prod/coprod は直積・直和、nat は ℕ、inflist(A) は `ℕ → A`（`CPL/Examples/SetModel.lean`） | Prop 3.3.3 |
| 3f-2 ✅ | 集合モデル（残り）: conat は `ℕ∞`、list(A) は `List A`、exp(A, B) は `A → B`（`CPL/Examples/SetModelConat.lean`, `SetModelList.lean`, `SetModelExp.lean`）。宣言された関手の射への作用（注入・射影の自然性）を Prop 3.4.4 から取り出した（`CPL/CDT/UniversalNat.lean`） | Prop 3.3.5 |
| 3g-1 ✅ | 随伴があるときの dialgebra と代数の対応。H ⊣ G₀ なら DAlg(F₀, G₀) ≌ Alg(H ∘ F₀)、F₀ ⊣ K なら DAlg(F₀, G₀) ≌ CoAlg(K ∘ G₀)。始 H_A∘F_A-代数から `LeftAt`、終 K_A∘G_A-余代数から `RightAt`（逆向きも）。論文の Thm 3.5.5 の `K_A ∘ F_A` は `K_A ∘ G_A` の誤り（deviations.md D21）。Ex 3.5.3, 3.5.4（`CPL/CDT/ExistenceAdj.lean`） | Thm 3.5.2, 3.5.5 の証明の前半, Ex 3.5.3, 3.5.4 |
| 3g-2 ✅ | Adámek の定理: 初期対象をもち、ω-鎖 0 → T0 → T²0 → … の余極限があり T がそれを保つとき、余極限が始 T-代数になる。双対（終対象、ω-極限、終余代数）。Mathlib にはない。初期対象の仮定は論文にない（D21）。鎖は Mathlib の `Functor.ofSequence`/`ofOpSequence`。仮定は個々の余錐（極限の余錐と、T による像が余極限であること）で述べ、インスタンス版（`initialAlgebra`、`terminalCoalgebra`）も置いた（`CPL/Category/Adamek.lean`） | Prop 3.5.1 |
| 3g-3 ✅ | 3g-1 と 3g-2 から Thm 3.5.2, 3.5.5。各 A で `LeftAt` を作り（`leftAt`）、Left(A) = colim (H_A∘F_A)ⁿ(0) は定義から `rfl`（関手 `leftFunctor` の対象としても）。T_A の ω-余連続性は H_A が左随伴であることから。Right は双対（`rightAt`、lim (K_A∘G_A)ⁿ(1)）。Ex 3.5.6 は抽象的な部分だけ: CCC で F_{I,O} の右随伴 exp(I, ·) × · を作り（`dynAdjunction`）、dyn′(I, O) が exp(I, ·) × O の終余代数であること（とその逆）（`CPL/CDT/Existence.lean`） | Thm 3.5.2, 3.5.5, Ex 3.5.6 |
| 3g-4 ✅ | 脚注 10 の超限版（2026-12-20 に追加）。順序数の代わりに整列型 `J`（`SuccOrder`、`WellFoundedLT`、極限は `Order.IsSuccLimit`）で添字づけ、鎖を `J ⥤ Coalgebra T` として扱う（段 T^α(0) → T^{α+1}(0) は T^α(0) 上の余代数構造）。(1) 鎖の存在: 忘却関手 `Coalgebra T ⥤ C` が余極限を作ることを示し、Mathlib の超限反復（`SmallObject.SuccStruct.iterationFunctor`）を ⟨X, x⟩ ↦ ⟨T X, T x⟩ に適用。(2) 段 j で収束（余代数構造が同型）すれば、その逆で T^j(0) が始 T-代数（代数への射を超限帰納で構成、`SuccOrder.limitRecOn`）。各段が再帰的余代数であることは Adámek–Milius–Moss の Ex 7.4.3(5)、構造が同型な再帰的余代数が始代数の逆であることは Capretta–Uustalu–Vene の Prop 7(a)（2026-12-24 に出典を docstring に追記）。収束の十分条件（T が正則基数 κ の鎖の余極限を保てば κ で収束）は §8.1 に記録のみ（`CPL/Category/Transfinite.lean`） | 脚注 10 |
| 3g-5 ✅ | Ex 3.5.6 の結論 dyn′(I, O) ≅ exp(list(I), O)（2026-12-25 に追加）。list 対象（`ListObj`）をもつ CCC で、exp(list(I), O) が exp(I, ·) × O の終余代数であることを直接示す: 余代数射 X → exp(list(I), O) と list の代数射 list(I) → exp(X, O) はどちらも X × list(I) → O の転置で、条件はともに w(a, nil) = o(a), w(a, cons(i, l)) = w(δ(a)(i), l)。終余代数の一意性から同型（`RightAt.isoDynList`）。論文の計算（各段 Tⁿ(1) ≅ exp(1 + I + ⋯ + Iⁿ⁻¹, O) とその極限 exp(1 + I + I² + ⋯, O)）は辿らない（D21、`CPL/CDT/DynList.lean`） | Ex 3.5.6 |

3a は第 2 章と独立なので、Phase 1 の直後に並行して進められる（早い段階での成果になる）。

**3d についての注記**: 当初は「CDT で宣言した 1/prod/exp から CCC の等式（Ex 2.5.3）が導けること」を予定していた。しかし Fig 2.1 の CCC シグネチャと CDT 宣言から得られるシグネチャでは、`pair` と `curry` の変数の順序が異なる（λ(X, Y, Z) と λ(Z, X, Y)。論文でもそうなっている）。そのため、シグネチャの射（Def 2.2.4）では両者を結べない。代わりに、論文 3.3 節の主張そのもの（各宣言がモデルで普遍性を満たすこと）を形式化した。

**3e についての注記**: 命題は Mathlib の CCC で述べ、nat・list・ladjlist・radjlist は宣言の普遍性をそのまま書いた構造体（`CPL.NNO`、`ListObj`、`LAdjList`、`RAdjList`）で与えた。CDT のモデル（ライブラリの宣言列のモデル）から Mathlib の `CartesianMonoidalCategory`/`MonoidalClosed` とこれらの構造体を作る橋渡しは、3f の後に行った（`CPL/Examples/LibraryCCC.lean`: `cartesian`, `closed`, `nno`, `listObj`）。射影・注入の自然性（`CPL/CDT/UniversalNat.lean`）で ξprod の射への作用を Mathlib の `⊗` と同一視している。命題 3.3.8 の論文の証明には飛躍があり、補った（deviations.md の D12）。

**完了条件**: 3a〜3e。3f は第 4 章の健全性をモデルで確かめるのに役立つので、3e と同時期に行うとよい。

### Phase 4: Categorical Programming Language（L、最難関）

| ステップ | 内容 | 論文 |
|---|---|---|
| 4a ✅ | productive な関手式、computable な left/right object、unconditioned な object。関手記号の productivity は Bool の述語として宣言列に沿って拡張し、すべて決定可能。Fig 3.1 の宣言列が computable で、ladjlist/radjlist が computable でないことを `decide` で確認 | Def 4.1.5, 4.1.6 |
| 4b ✅ | 元（`T` からの式、`T` は終対象として与える）、正準元（`DeclSeq.Canonical`）、正準元の形の分類（Prop 4.3.4、恒等射の例外つき）。宣言列のエントリと記号の分類（`DeclSeq.entry`, `classify`, `classifyNT`, `classifyFac`）、Library での例 | Def 4.1.1, 4.1.3, **Prop 4.3.4** |
| 4c ✅ | 簡約 ⟨e,c⟩ ⇒ c′ と ⟨c,E,R⟩ ⇝ ⟨ψ_R(e⃗), c′⟩ を相互帰納的な述語（`DeclSeq.Red`, `DeclSeq.Dest`）として定義し、決定性を示す。関手適用は規則 FN で LFEQ/RFEQ の右辺に展開する（deviations.md D14）。Library での簡約の例。「行き詰まらないこと」は正規化（4e）の系として得る | **Def 4.1.7** |
| 4d ✅ | REQC、簡約の健全性（自由圏の ≡ で e∘c ≡ c′、≡ の健全性により任意のモデルで成立）。computable な宣言列を仮定し、⇝ についても同時に示す（deviations.md D15）。Library での例 | **Prop 4.1.4, Thm 4.3.1** |
| 4e ✅ | F̃（Knaster–Tarski）、Ω、calculable、関手は計算可能性を保つこと、各構成子が calculable であること、正規化。T は自然変換のない右対象（`IsTerminal`）とする。一般の productive な定義域を扱うため、形 (P) を「すべての E_{P,k} が P」に強め、R-NAT-F の第 1 前提を α_{P,j} の簡約にした（deviations.md D16）。Library での例 | Def 4.3.5–4.3.7, Prop 4.3.9, Lemma 4.3.10–4.3.15, Thm 4.3.16, Cor 4.3.17, **Thm 4.3.2, Cor 4.3.3** |
| 4f ✅ | computable な対象は領域方程式の解であること（任意の構造で、Mathlib の `Endofunctor.Algebra` の始代数・終余代数として。同型は Lambek の補題から）、productive な関手は積に分解されること（対象の水準で。D16 の形 (P) のおかげで指数は不要。deviations.md D17）。Library での例 | Thm 4.4.1–4.4.3 |
| 4g-1 ✅ | 無条件な正準元（`UCan`）、FULL 簡約（`FRed`、`FDest`）、FULL の健全性（LAZY の健全性の補題を流用）、FULL ⇒ LAZY（LAZY の正規化から）。Library での例（deviations.md D18） | Def 4.5.1, 4.5.2, Prop 4.5.3 |
| 4g-2 ✅ | FULL の正規化。F̃ を無条件な正準元と FULL 簡約で定義し直す Tait 法（4e と同じ構成）。FULL-C-FACT の p = I の場合と FDest.app を修正（deviations.md D19）。FULL の決定性。Library での例 | **Thm 4.5.4** |
| 4h-1 ✅ | 実行可能な評価器（2026-12-28 に着手）。燃料付きの `DeclSeq.eval`: 1 段ぶんの関数 `Evaluator.step`（`Red` と `Dest` の組）を燃料の回数だけ重ねる。記号は `classify` 系で宣言に戻し、引数の長さは `castArgs` で検査して合わせる。健全性 `eval_sound`（`eval n e c = some c' → ⟨e, c⟩ ⇒ c'`）。Fig 3.1 での例を `#guard` で実行し（`CPL/Examples/Eval.lean`、表示は `CPL/Prog/Show.lean`）、1 つはカーネルでも計算して導出を得る（`fstPair_red'`） | 5.1 |
| 4h-2 | 完全性: 正規化（Thm 4.3.2）と決定性から、`⟨e, c⟩ ⇒ c'` なら十分な燃料で `eval` が `c'` を返す | 5.1 |
| 4h-3 | `samples/` の小さな例を Lean の宣言列に移し、Haskell 実装と結果を比べる | 5.1 |

**Phase 4 の設計メモ（4a の時点）**:
- 簡約で扱う式は、自由圏と同じ ground な注釈付き式（`GExp`）とする予定。正準元は `GExp` の部分集合を表す帰納的述語か別の帰納型にする。4b で決める。
- 簡約規則は「宣言列のどの宣言の記号か」に依存する。宣言列の各宣言について、途中のシグネチャ S_k、宣言 D_k、シグネチャの射 S_k.extend D_k ⟶ S' を組にした「エントリ」（`DeclSeq.Entry`, `ds.entry i`）を使う。規則はエントリについて量化して述べる。証明では分類関数 `classify`/`classifyNT`/`classifyFac`（どの記号も初期シグネチャの記号か、ちょうど1つのエントリの記号）を使う。4b で作った（`CPL/Prog/Entry.lean`）。異なる個数の変数をもつ記号の比較はシグマ型（`FSig.AnySym` など）で行う。
- 論文は「元に関手は現れない（factorizer で置き換えられる）」と仮定する。一方で L-FACT は E[ψ_L(e⃗)/L] を作るので、関手適用が現れる。4c で、関手適用を LFEQ/RFEQ の右辺に展開する規則 FN を加えた（deviations.md D14）。
- 簡約関係（4c）は ground な式全体の上の相互帰納的な述語で、規則の右辺（L-FACT・R-NAT・FN の前提の式）は `mapE` で直接書いた。4d では、これらが LEQ/REQ/LFEQ/RFEQ の例（`TEq.inst` と signature morphism による rename）と構文的に一致することを示して健全性を導いた（`CPL/Prog/EntryEq.lean`）。
- 4d の証明では、型を明示しない ≡（`FreeCat.Eqv`、ある型での `Rel`）を使うと、型の一致を毎回示さずに推移律・合成・結合律を使える（型が一意なので）。4e でも等式の計算にはこれを使うとよい。
- 4e では Thm 4.3.1（`DeclSeq.Red.sound`）により、簡約の結果が正準元で型が保たれることを前提にできる。
- 4e（完了）: F̃ は宣言列に沿って定義した（`DeclSeq.interpFrom`、productivity と同じ形）。単調性の証明を定義に含めないため、不動点は任意の写像の lfp/gfp（`SetFix`）とし、単調性は後で示した。各エントリの性質（単調性、Prop 4.3.9、productive な引数での成分の取り出しと ⇝ の存在）をまとめて `GoodAt` とし、宣言の順序に関する強い帰納法で示した。β に関する帰納法は lfp の帰納法と gfp の余帰納法に置き換えた。

**リスクを下げる進め方（推奨）**: 一般の CDT 宣言でいきなり始めず、まず **具体的な宣言（1, prod, exp, nat, coprod, list, inflist）に固定した「縦切り版」** で 4b〜4e を通す。そのあと一般化する。論文の 4.3 節は「単純な left object の場合」や「R̃′ の 2 つの形」（脚注 2, 3）だけを示し、一般の場合を「明らか」としている。縦切り版で証明の骨格を確かめてから、一般の (RC)/(LC)/(P) の形に広げる。

**注意点**:
- 4.3 節の R̃ の定義は「⟨α_R, ψ_R(e)∘c⟩ ⇒ c′ が存在して…」という形で、簡約関係自体を参照している。exp のように反変の位置があると F̃ は反単調になる。宣言する対象自身は共変にしか現れないという制約（Def 3.2.2）で単調性が保たれることを、宣言の順序に関する帰納法で示す必要がある。
- ⇝ 関係の「E は c の型より一般的」という条件は、ground な内在的型付けでは「E に R を代入すると c の型になる」という等式で表す。

**完了条件**: Thm 4.3.1 と Thm 4.3.2 が一般の computable な宣言列に対して `sorry` なしで証明できている。

### Phase 5: 発展（**当面対象外**）

- 5.2 節の型付きλ計算（μ 型）への埋め込みと、その正規化
- 2.4.8 の主型推論を実装し、Haskell 実装の `Typing.hs` と比較する

論文の範囲を超える追加（2026-12）:

| ステップ | 内容 | 論文 |
|---|---|---|
| 5a ✅ | `nat → conat`（`copr(pr(in1, in2 ∘ case(zero, succ)))`）が mono であること。論文では未解決（pdf p.72）。二項余積を持つ CCC で、`nat` と `conat`（`CPL.Conat`）を構造体として述べて示す。打ち切り `t : nat × conat → nat` が `v` との合成で min になり、min が可換であることを使う（`docs/nat-conat-mono.md`、`CPL/CDT/Conat.lean`） | 3.3.6 の注記 |
| 5b ✅ | 5a を Fig 3.1 の任意のモデルに適用する。モデルの `coprod` から `HasBinaryCoproducts` と `CPL.Conat` を作り（`conatObj`）、Mathlib の `1 ⨿ X` とモデルの `coprod(1, X)` の同型（`sumIso`）で付け替える。モデル自身の `copr`・`pr`・`in1`・`in2`・`case` で書いた `nat → conat` が mono であることを示す（`toConatC_mono`、`CPL/Examples/LibraryConat.lean`） | 3.3.6 の注記 |
| 5c ✅（一部） | 5b を自由モデル（Prop 2.6.8、`FreeCat.models`）に適用する（`free_toConatC_mono`）。CPL の式 `copr(pr(in1, in2 ∘ case(zero, succ)))` の同値類が `toConatC` と一致することを示して、`u ∘ e₁ ≡ u ∘ e₂ → e₁ ≡ e₂` という構文の形にするのは未着手（§8.1） | 3.3.6 の注記 |

---

## 4. Claude Code で作業するための規約（`lean/CLAUDE.md` に書く内容）

- ビルド: `cd lean && lake build`。作業の区切りごとに全体をビルドする。
- 各定義・定理の docstring に論文の番号を書く（例: `/-- Hagino Def 2.4.5 -/`）。`docs/paper-map.md` を同時に更新する。
- 論文の誤り・省略・定義の変更は必ず `docs/deviations.md` に記録する（何が、なぜ、どう変わったか）。
- `sorry` は作業ブランチでは許すが、マイルストーンを閉じる時点では残さない。`grep -rn sorry CPL` で確認する。
- 1 ファイルは数百行程度に抑え、ビルド時間とコンテキスト消費を小さくする。
- 定理の主張を先に `sorry` 付きで並べてから証明を埋める（statement-first）。主張の妥当性を早くレビューできる。
- ブランチ運用: `lean` ブランチを形式化の統合ブランチとする。作業は `lean-<phase>-<topic>`（例: `lean-phase2-variance`。`lean` ブランチがあるので `lean/...` という名前は git の制約で作れない）のようなブランチで行い、1 フェーズ（または 1 ステップ）ごとに **`lean` 向けの PR**（`gh pr create --base lean`）を作ってマージする。全体が一通りできてから `lean` → `master` の PR を作る。→ 2026-12 に master へマージした（2i を除く）。以降は作業ブランチから `master` へ直接 PR を作り、`lean` ブランチは使わない。
- リポジトリ直下の作業ファイル（`cutsea.cpl` など）は形式化のコミットに含めない。

---

## 5. 外部ライブラリについて

### 5.1 Mathlib を使うかどうか（**使うことに決定**、2026-12-08）

3g（存在定理）を対象外にしたので、Mathlib が決定的に効く箇所は減った。差が出るのは主に次の点。

| 観点 | Mathlib を使う | Batteries のみ（self-contained） |
|---|---|---|
| Phase 1（圏論の基礎） | ほぼ不要になる（`Category`, `Functor`, `NatTrans`, `Adjunction`, `Opposite`, 積圏, `Discrete`, `IsInitial`/`IsTerminal`, `Type` の圏がそろっている） | S〜M 規模で自作する |
| 証明の自動化 | `aesop_cat`, `ext`, `simp` 補題群, `eqToHom` 補題が使える。圏の等式の証明が大幅に短くなる | 自作の小さな `simp` セットとマクロ |
| 定理の主張の一般性・信頼性 | Prop 3.1.5 を Mathlib の `Adjunction` と結べる。CSL 構造を任意の Mathlib の圏に対して述べられる。Lambek の補題（`Endofunctor.Algebra`）など、4.4 節で使える既存結果がある | 主張は自前の定義に対するものになる |
| 2.6 節の自由圏 | `CategoryTheory.Quotient` などを流用できる可能性がある | `Quot` で自作（難しくはない） |
| 4.3 節の不動点 | `OrderHom.lfp`/`gfp` がある | Knaster–Tarski を自作（小さい） |
| 第 2 章の構文・第 4 章の簡約と正規化 | **ほとんど効かない**（主線の大部分はここ） | 同左 |
| 混合変性関手の HEq 問題 | 根本的には解消しない | 同左 |
| コスト | 初回のキャッシュ取得（数 GB）。Mathlib のバージョン追従。Claude Code が存在しない補題名を使う誤りが増える | 依存が軽く、ビルドが速い。バージョン追従はほぼ不要 |

見立て:「self-contained であること」自体に強いこだわりがなければ、**Mathlib を使う方がよい**と考える。工数の削減は Phase 1 と第 3 章の圏論部分が中心で全体の 2〜3 割程度だが、定理の主張を標準的な定義に対して述べられる利点が大きい。決めるなら Phase 1 に入る前がよい（後から乗り換えると圏論層を作り直すことになる）。

### 5.2 その他

| 箇所 | 対処 |
|---|---|
| 集合モデルの余帰納型（inflist, conat） | `ℕ → A` や単調列で表現する（問題なし） |
| 4.3 節の順序数 | Knaster–Tarski で回避する（問題なし） |

---

## 6. 決定事項

1. 公理: `propext`, `Quot.sound`, `Classical.choice` を使ってよい。
2. Lean: stable。当初の決定は v4.36.0 への固定だった。2026-12-25 に週次の自動更新（`.github/workflows/lean-bump.yaml`）を導入したので、現在のバージョンは `lean-toolchain` と `lakefile.toml` を参照（§2.2）。
3. Mathlib を使う（Batteries は Mathlib 経由で入る）。
4. Markdown 化した論文テキストはローカルだけに置く（`.gitignore`）。
5. 3g（3.5 節）、4h（評価器）、第 5 章は当面対象外（4h は 2026-12-28 に 4h-1〜4h-3 として対象に戻した）。4f（4.4 節）と 4g（4.5 節）は対象に含める。→ 2026-12-18 に 3g を 3g-1〜3g-3 として対象に戻した（§3）。2026-12-20 に脚注 10 の超限版の構成と「収束すれば始代数」を 3g-4 として追加した。収束の十分条件（accessible な T）、Ex 3.5.6 の極限の具体的な計算（`exp(1+I+I²+…, O)`、結論の同型は 2026-12-25 に 3g-5 として別証明で形式化）、Type で Fig 3.1 の left object が存在すること、Prop 3.4.4 の逆（Left があれば構造がモデルに拡張できること）は対象外のまま。
6. 論文の穴は定義を直して先へ進め、`docs/deviations.md` に記録する。
7. ブランチ: 作業ブランチから `lean` へ PR をマージしていき、全体ができてから `lean` → `master`。master へのマージ（2026-12）以降は、作業ブランチから `master` へ PR を作る。

---

## 7. 進め方の順序（まとめ）

```
Phase 0 ─▶ Phase 1 ─┬─▶ 3a (Dialgebra, Left/Right) ───────────────┐
                    └─▶ 2a→2b→2c→2d→2e→2f→2g→2h (Thm 2.6.9) ──────┤
                                                                  ▼
                              3b→3c→3d→3e (+3f) ─▶ 4a→4b→4c→4d (Thm 4.3.1)
                                                     │
                     縦切り版 4b–4e（具体的な宣言） ─────┴─▶ 一般版 4e (Thm 4.3.2) ─▶ 4f, 4g
```

Phase 0〜4 の対象範囲（3g、4h、第 5 章を除くすべて）は 2026-12 に完了し、master にマージした。今後の課題は §8 にまとめた。

---

## 8. 今後の課題（2026-12 時点の引き継ぎ）

計画した範囲はすべて終わった。以下は、対象外にした項目や部分的に済ませた項目に取り組むときのためのメモ。着手するときは、ここから該当する項目を §3 の表に移して進める。

### 8.1 対象外にした項目

**3g: Left/Right の存在（3.5 節、Prop 3.5.1, Thm 3.5.2, 3.5.5, Ex 3.5.3–3.5.6）** → 2026-12-18 に着手し、2026-12-20 に完了。§3 の 3g-1〜3g-3 に移した。以下は着手前のメモ。
- 着手前の状況: `LeftAt F G A`/`RightAt F G A`（`CPL/CDT/Dialgebra.lean`）は存在を仮定して与える構造で、存在は示していない。CDT のモデル（3c）も、宣言された関手の解釈が与えられていることを前提にしている。
- Thm 3.5.2 の証明は 2 つに分かれる。(a) Prop 3.5.1（ω-鎖 0 → T0 → T²0 → … の余極限が始 T-代数。Adámek の定理）、(b) G_A ⊣ H_A のとき、始 T_A-代数（T_A = H_A ∘ F_A）が DAlg(F_A, G_A) の始対象になること。(b) は随伴の hom 同型の自然性だけで示せ、(a) と独立なので先にやるとよい。結果は `LeftAt F G A` を作る形にすれば、既存の Left の関手性（Prop 3.1.4）や随伴との対応（`CPL/CDT/Adjoint.lean`）にそのまま繋がる。Thm 3.5.5 は双対（Right、ω-極限、右随伴）。
- Mathlib（v4.36.0）には (a) が見当たらない（`Endofunctor.Algebra` にあるのは Lambek の補題 `Algebra.Initial.str_isIso` など）。自作するなら ω-鎖は `ℕ ⥤ C`、仮定は `HasColimitsOfShape ℕ C` と `PreservesColimitsOfShape ℕ F_A`。左随伴が余極限を保つことは Mathlib にある。脚注 10 の超限版は対象外でよい。

**3g-4 の続き: 超限の始鎖が収束する条件（未着手、2026-12-20 の検討メモ）**
- 脚注 10 は鎖を順序数まで延ばす作り方を述べるだけで、収束は主張していない。収束しない例: Type の冪集合関手 P。Type は余完備だが、始代数があれば Lambek の補題で X ≅ P X となり Cantor の定理に反する。順序集合（完備束上の単調写像）なら必ず収束し、Mathlib にも `OrdinalApprox.lfpApprox_ord_eq_lfp` があるが、圏では対象の大きさのため成り立たない。Set の関手では「始代数が存在する ⇔ 始鎖が収束する」（Adámek–Trnková）。
- 十分条件: T がある正則基数 κ について長さ κ の鎖の余極限を保つ（accessible）なら、鎖は κ で収束する。ω-余連続は κ = ℵ₀ の場合で Prop 3.5.1。
- 形式化の方針: `J = κ.ord.toType`（`Cardinal.IsRegular`）とし、T が `(initialChain T J).W ⋙ forget` の余極限を保つと仮定して、極限の段 κ の余代数構造が同型であることを示す。鍵は「極限の段では後者の段が共終で、ずらした鎖の余極限が元と一致する」ことで、3g-2 の `shiftCocone` の一般化。κ-filtered の道具（`IsCardinalFiltered` など）は Mathlib の small object argument にある。ただし `J` は最大元を持たない型なので、段 κ を含めるには `J` に最大元を足す（`WithTop`）か、`Set.Iic` で切る工夫が要る。規模は 3g-4 と同程度以上の見込み。
- `F_A = F(·, A)` は Mathlib の `Prod.sectL` などで作れるが、`def` なので `rw` が効かない場合がある（`lean/CLAUDE.md` の pitfalls、`CPL.param` を参照）。

**4h: 実行可能な評価器（5.1 節）** → 2026-12-28 に着手し、§3 の 4h-1〜4h-3 に移した。以下は着手前のメモ。
- 現状: 簡約は関係（`DeclSeq.Red`/`Dest`、`CPL/Prog/Reduction.lean`）として定義し、決定性（`ReductionDet.lean`、FULL は `FullDet.lean`）と正規化（Thm 4.3.2、4.5.4）を示した。正規化から `Classical.choose` で「評価関数」は作れるが実行できない。
- 方針の候補: 燃料付きの関数 `eval : ℕ → GExp → Option GExp` を定義し、(i) `eval n e = some c → Red e c`、(ii) 正規化と決定性から `∃ n, eval n e = some c`（`c` は簡約の結果）を示す。記号の比較には `DeclSeq.classify` 系（`CPL/Prog/Entry.lean`、`def` で定義済み）が使える見込みだが、計算可能か（`noncomputable` や古典論理に依存していないか）は確認が必要。
- 注釈付きの式（`GExp`）は型を持つので、ユーザーが書く注釈なしの式から評価するには型推論も実行可能にする必要がある（次項）。
- 検証: `samples/` の例（`*.cdt`、`*.cpl`）や論文 5.1 節の実行例について、Haskell 実装（`src/Simp.hs`）と結果を突き合わせる。具体的な宣言列は `CPL.CDT.Library.seq`（Fig 3.1）を使えるが、`samples/` の宣言を Lean の宣言列にする作業が要る。

**2i の実行可能版（主型推論の実装、§3 Phase 5 の 3 項目目）**
- 現状: 2i は存在の証明だけ（deviations.md D20）。記号の等価性は古典的に判定し、射変数の型には `DecidableEq V` を仮定している。
- 方針: 単一化を Robinson のアルゴリズムとして関数で定義し、`FExp.exists_mgu` の証明（`CPL/CSL/Unify.lean` の `exists_mgu_aux`。変数の数と式の大きさに関する辞書式の強い帰納法）をそのまま停止性と正当性の証明に使う。シグネチャの記号型に `DecidableEq`（変数の個数・varity が違う記号の比較はシグマ型で）を仮定する必要がある。推論は `exists_famPrincipal`（`CPL/CSL/Inference.lean`）の構成（部分式ごとの主型を互いに素な変数に付け替え、共有される射変数の型を単一化する）を関数にすればよい。比較対象は Haskell の `src/Typing.hs`、`src/Subst.hs`。

**5c の構文版: `nat → conat` の打ち消し可能性を CPL の式で述べる**
- 目標: `u = copr(pr(in1, in2 ∘ case(zero, succ)))` を `GExp S₁₀` で書き、`FreeCat.Rel theory K conatE (u ∘ e₁) (u ∘ e₂) → FreeCat.Rel theory K natE e₁ e₂` を示す。
- 現状: 自由モデルで `toConatC` が mono であることまでは示した（`free_toConatC_mono`）。足りないのは、式 `u` の同値類（`den_free` により `den u`）が `toConatC` であること。
- 障害: `toConatC`・`predNatC`・`nno.pr`・`caseC` は `∃!` の `choose` で定義しているので、`den` が同じ普遍性を満たすことを示して一意性で一致させる必要がある。しかし `left_inj_universal`・`left_universal`・`right_universal`（`CPL/CDT/Universal.lean`、`CPL/Prog/DomainEq.lean`）は witness の `leftDesc`/`rightLift` の性質を証明の中でだけ使い、補題として出していない。また `natE.obj ξ.fn _` と `natC ξ`、`ξ.nt zeroNT _` と `(ξ.reduct …).nt …` は命題としてだけ等しい（`rfl` では通らない）ので、記号（`in1`, `in2`, `zero`, `succ`, `case`, `pr`, `copr`）ごとに HEq/eqToHom の補題が要る。
- 方針: 2 段階に分ける。(i) Fig 3.1 のモデルで、宣言された記号の `den` が意味側の普遍射と一致することを一般に示す（`leftDesc`/`rightLift` の性質を補題として取り出す）。(ii) それを使って 5c の構文版を示す。見積もりは 500〜800 行。

**第 5 章: 型付き λ 計算（5.2 節、Def 5.2.1, Ex 5.2.2–5.2.7）**
- 型は μρ.(σ₁, …, σₙ)（left object に対応）と νρ.(σ₁, …, σₙ)（right object に対応。論文では下線付き μ と上線付き μ で、TeX ソースの `\minfix` / `\maxfix`。pdftotext ではどちらも µ になるので `docs/paper/tex/ch5.tex` で区別を確認する）と → から作る。CPL の宣言が λ 計算の型として加えられることと、その正規化が内容。
- 既存の正規化（4e、Tait 法）の構成が参考になる。どの程度まで形式化するか（埋め込みの定義だけか、正規化の保存まで示すか）は着手前に決める。

### 8.2 対象範囲の中で部分的に済ませたもの

- D9: 自由構造では、自由変性（`⊥`）の引数を持つ関手記号がないことを仮定した（`FSig.NoFree`）。自由変性の引数を捨てる簡約は形式化していない。CDT 由来のシグネチャは D11 によりこの仮定を満たすので、第 3・4 章には影響しない。
- D17: Thm 4.4.3 は対象の水準でだけ示した（`Splits`）。`B⃗` についての自然性と `F` の関手性は、第 2 章の混合変性の圏から残りの引数への関手が必要になるので示していない。
- 正規化（4e, 4g-2）では、`T` を自然変換のない右対象（`ds.IsTerminal T`）とした（D16）。論文の「T は終対象」をこの形で述べている。

### 8.3 保守

- Lean と Mathlib を上げるときは、`lean-toolchain` と `lakefile.toml` の Mathlib のタグを同じ PR で揃えて変え、`lake update` のあと全体をビルドする（毎週の自動 bump が行う: `docs/auto-bump.md`。この計画書の中のバージョン番号は決定時点のもので、自動では更新されない）。名前の変わった Mathlib の補題（deprecated の警告も CI では `--wfail` でエラーになる）を直す。
- `CPL/CSL/Inference.lean`（約 600 行）は目安の「数百行」より長い。手を入れるときは、`Exp.Typing` などの定義と族の主型（`exists_famPrincipal`）と構成子ごとの場合分けに分けるとよい。
- 論文テキスト（`docs/paper/`）はローカル専用で git にない。新しい環境では PDF をユーザーから受け取り、章ごとのテキストと `INDEX.md` を作り直す（`lean/CLAUDE.md` の「The paper」）。
