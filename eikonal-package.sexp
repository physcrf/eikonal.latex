(:name "latex"
 :version "0.8.0"
 :api-version 13
 :kind :runtime
 :description "LaTeX import/export for eikonal，含 physics.sty 与 ebib .bbl"
 :summary "LaTeX ↔ .eikon：无损往返、physics.sty、.bbl 生成"
 :systems ("eikonal.latex")
 :entry-system "eikonal.latex"
 :requires (("ebib" ">=0.1"))
 :provides (:modes ("latex-mode")
            :file-types ("tex" "ltx" "latex")))
