(module plugins.treesitter
  {autoload
   {a aniseed.core
    r r
    parsers nvim-treesitter.parsers
    ts nvim-treesitter}
   require-macros [macros]})

(def- rainbow
  ["#8BE9FD"
   "#50FA7B"
   "#FFB86C"
   "#FF79C6"
   "#BD93F9"
   "#FF5555"
   "#F1FA8C"])

(def- openscad-parser
  {:install_info {:url "https://github.com/openscad/tree-sitter-openscad"
                  :queries "queries"}})

(def- langs 
  [:bash
   :c ; required by nvim-treesitter or help docs are broken??
   :clojure
   :css
   :dockerfile
   :fennel
   :go
   :haskell
   :html
   :javascript
   :jsdoc
   :json
   :lua
   :markdown
   :markdown_inline
   :kotlin
   :nix
   :openscad
   :prisma
   :pug
   :query
   :regex
   :rust
   :solidity
   :slint
   :swift
   :templ
   :toml
   :tsx
   :typescript
   :vim
   :vimdoc])
             
(defn init []
  (let [id (vim.api.nvim_create_augroup :TreeSitterUser {:clear true})]
    (r.for-each
      (fn [lang] 
        (vim.api.nvim_create_autocmd :FileType
                                     {:group id
                                      :pattern lang 
                                      :callback (fn [] 
                                                  (wo! foldmethod :expr)
                                                  (wo! foldexpr "v:lua.vim.treesitter.foldexpr()")
                                                  (bo! indentexpr "v:lua.require'nvim-treesitter'.indentexpr()")
                                                  (vim.treesitter.start))}))
      langs)
    (vim.api.nvim_create_autocmd :User 
                                 {:pattern :TSUpdate
                                  :callback (fn []
                                              (tset parsers :openscad openscad-parser))
                                  :group id})))
            
(defn main []
  (ts.install langs)) ; required by nvim-treesitter or help docs are broken

     ; :incremental_selection {:enable true
     ;                         :keymaps                    ; mappings for incremental selection (visual mappings)
     ;                         {:init_selection "gni"      ; maps in normal mode to init the node/scope selection
     ;                          :node_incremental "gni"    ; increment to the upper named parent
     ;                          :scope_incremental "gci"   ; increment to the upper scope (as defined in locals.scm)
     ;                          :node_decremental "gnd"}}  ; decrement to the previous node
     ;
     ; :playground {:enable true}
     ; :query_linter {:enable true}
     ; :matchup {:enable true :disable [:c]}))
