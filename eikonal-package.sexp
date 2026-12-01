(:name "latex"
 :version "1.0.0"
 :api-version 13
 :kind :runtime
 :description "LaTeX import/export for eikonal，含 physics.sty 与 ebib .bbl"
 :summary "LaTeX ↔ .eikon：无损往返、physics.sty、.bbl 生成"
 :systems ("eikonal.latex")
 :entry-system "eikonal.latex"
 :requires (("ebib" ">=0.1"))
 :provides (:modes ("latex-mode")
            :file-types ("tex" "ltx" "latex"))
 :commands (com-latex-export
            com-latex-import
            com-latex-import-buffer
            com-latex-physics-report
            com-latex-preview)
)
