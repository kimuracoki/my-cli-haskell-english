# English Practice CLI

英作文練習用のシンプルなCLIツールです。  
日本語の文が出題され、英訳を入力すると模範解答と比較し、LanguageToolで文法チェックを行います。

---

## インストールと実行

```bash
cabal build
sudo cp dist-newstyle/build/aarch64-osx/ghc-9.12.2/my-cli-0.1.0.0/x/my-cli/build/my-cli/my-cli /usr/local/bin/eng-practice
eng-practice
```

---

## 例

```
English Practice CLI (:q で終了)

Japanese: すぐに戻ります。
Your English: I will be back soon.

Model answer:
I will be back soon.

Result: ◎ 完全一致です。

Grammar check (LanguageTool):
1. 文法上の問題は特に見つかりませんでした。
--------------------------------
```

---

## 構成

```
my-cli/
├── app/Main.hs
├── data/corpus.tsv
└── my-cli.cabal
```
