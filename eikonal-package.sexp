(:name "latex"
 :version "0.2.1"
 :api-version 12
 :kind :runtime
 :description "LaTeX import/export for eikonal，含 physics.sty 与 ebib .bbl"
 :summary "LaTeX ↔ .eik：无损往返、physics.sty、.bbl 生成"
 :systems ("eikonal.latex")
 :entry-system "eikonal.latex"
 :requires (("ebib" ">=0.1"))
 :provides (:modes ("latex-mode")
            :file-types ("tex" "ltx" "latex")))
