(:name "latex"
 :version "1.0.0"
 :api-version 13
 :kind :runtime
 :description "LaTeX → eikonal 语义导入，导出复用 core 结构导出"
 :summary "LaTeX → .eikon：标题/公式/引用/图表的语义导入"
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
