# 進捗の履歴

## 2026-12-22 (まとめる前の「次にやること」)

### 次にやること

- **【完了 2026-08-28】testthat の導入**．実 API のテストを手元で回すときは
  `TEXTRA_TEST_LIVE` を立てる (`$env:TEXTRA_TEST_LIVE = '1'`)．無いと skip される．
- **【完了 2026-08-28】R3: API の失敗を `stop()` にした**．
  **エラーでも HTTP は 200 で返り，`resultset$code` に番号が入る** (実測)．
  `stop_for_status()` だけでは足りないので，`check_api_code()` で `error`・
  `resultset$code`・HTTP の3つを見ている．コード 510 は `message` が空なので，
  エラー文には必ず番号を出すこと．
- **【完了 2026-08-28】R2: `` `$`(_, "x") `` を普通の `$` に戻した**．
  `Depends` は R (>= 3.6) (httr の下限)．
- **【完了 2026-08-28】R5: b の形 (非推奨の経過を置く)**．
  `post_request()`・`extract_result()`・`base_url()` は警告を出す包みになり，
  実装は `api_post()`・`api_extract()`・`api_base_url()` へ移した．
  **次の版 (0.10.0 か 1.0.0) で `@export` ごと削除する**．CRAN 上の逆依存はゼロ．
- **【完了 2026-08-28】CRAN 0.9.0 の提出**．ユーザが `devtools::submit_cran()` を
  実行し，ウェブフォームでの確認まで完了した．**CRAN 側の審査結果 (受理/指摘) 待ち**．
  - 0.9.0 は**後方互換ではない** (失敗が NULL からエラーへ)．NEWS に Breaking と明記済み．
- **【完了 2026-08-28】`develop` を `main` へ fast-forward merge・push 済み**．
  main・develop とも `8ebfe14`．CRAN 版 (0.8.0) との差は今回の 0.9.0 提出で解消予定．
