(module plugins.symbols-outline
  {autoload 
   {a aniseed.core
    r r
    md utils.module
    utils utils
    outline outline}
   require-macros [macros]})


(defn main []
  (outline.setup {}))
