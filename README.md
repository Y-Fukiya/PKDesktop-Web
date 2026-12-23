# PK Desktop Web

合成データだけで試すNCAのデモです。計算はすべてブラウザの中で行い、入力した内容を外へ送りません。

公開先：https://y-fukiya.github.io/PKDesktop-Web/

- `site/`：公開する一式。表の加工はduckdb-wasm、NCAはwebRとPKNCAで行います。表示するたびに、これらを配布元（jsDelivr、r-wasm.org）から読み込みます。
- `site/nca_core.R`、`site/nca_mcp_contract.json`：ローカル版の計算をそのまま写したもの。`tools/build.R` が作るので、直接編集しません。
- `site/web_api.R`：画面と計算のつなぎ。
- 結果のCSVでは、`LZ_`で始まる列が終末相の根拠（点数、区間、R²、区間幅、回帰直線）です。
- `site/data/`：合成データと、照合に使うローカル版の値。
- `tools/demo_data.R`：合成データの作り方。
- `tools/build.R`：ローカル版を変えたら実行し直します。

ローカル版を変えたあとは、作り直してから画面の「ローカル版と同じ値か確かめる」で全件一致を確認してください。

手元で開くには、このフォルダで次を実行して http://127.0.0.1:3890/ を開きます。

    python3 -m http.server 3890 --bind 127.0.0.1 --directory site

公開先に反映するには、`main` にコミットしてから次を実行します（`site/` の中身が `gh-pages` に入ります）。

    git push origin main
    git subtree push --prefix site origin gh-pages
