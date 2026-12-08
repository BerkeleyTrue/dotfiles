(module plugins.guard
  {require
   {a aniseed.core
    r r
    md utils.module
    utils utils
    ft guard.filetype}
   require-macros [macros]})

(def- prettier-fts
  (->>
    ["javascript"
     "typescript"
     "typescriptreact"
     "html"
     "css"
     "scss"
     "less"
     "html"
     "jinja"
     "json"
     "jsonc"
     "yaml"
     "markdown"
     "markdown.corpus"
     "solidity"
     "graphql"]
    (r.join ",")))

(defn main []
  (->
    (ft prettier-fts)
    (: :fmt {:cmd "prettier" 
             :args [:--config-precedence :prefer-file
                    :--single-quote :true
                    :--trailing-comma :es5
                    :--print-width :80
                    :--tab-width :2
                    :--stdin-filepath] 
             :stdin true
             :fname true})) ; requires prettier for formatting

  (->
    (ft :nix)
    (: :fmt {:cmd "alejandra" :args [:-c :--quiet] :stdin true})) ; requires alejandra for formatting

  (->
    (ft "bash,sh,zsh")
    (: :fmt :shfmt)) ; requires shfmt for formatting

  (->
    (ft :templ)
    (: :fmt {:cmd "templ" :args [:fmt] :stdin true})) ; requires templ for formatting

  (->
    (ft :go)
    (: :fmt :lsp)
    (: :append :golines))
  (->
    (ft :haskell)
    (: :fmt :lsp))
  (->
    (ft :sql)
    (: :fmt :sql-formatter))
  (->
    (ft "clojure,clojurescript")
    (: :fmt :lsp))
  (->
    (ft :slint)
    (: :fmt :lsp))

  (->
    (ft :rust)
    (: :fmt :lsp))

  (->
    (ft :python)
    (: :fmt :black)
    (: :append :isort))

  (->
    (ft :kotlin)
    (: :fmt :lsp))
  (-> 
    (ft :openscad)
    (: :fmt {:cmd :scadformat :stdin true}))

  (g! guard_config {:fmt_on_save false
                    :refresh_diagnostic false
                    :save_on_fmt false
                    :always_save false})

  (augroup
    :GuardWOLsp
    {:event [:BufReadPre]
     :pattern :*.md
     :cmd "nnoremap <buffer> <silent> zf <CMD>Guard fmt<CR>"}
    {:event [:BufReadPre]
     :pattern :*.sql
     :cmd "nnoremap <buffer> <silent> zf <CMD>Guard fmt<CR>"}
    {:event [:BufReadPre]
     :pattern :*.openscad
     :cmd "nnoremap <buffer> <silent> zf <CMD>Guard fmt<CR>"}))
