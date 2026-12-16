
{}
  :about "|Machine-generated snapshot. Do not edit directly — changes will be overwritten. Use `calcit query` to inspect and `calcit edit`/`calcit tree` to modify. Run `calcit docs agents --contract` before mutations; use `--full` for first orientation or changed contract digest. Manual edits must follow format and schema conventions, then run `calcit edit format`."
  :package |stir-template
  :entries $ {} $ :default
    {} (:description |) (:init-fn 'stir-template.main/main!) (:mode :native) (:reload-fn 'stir-template.main/reload!) (:target :native)
      :feature-policy $ {}
      :modules $ []
      :type-slots $ {}
  :files $ {}
    'stir-template.alias $ %{} 'FileEntry
      :defs $ {}
        'a $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn a (attrs & children) (<*> :a attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'body $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn body (attrs & children) (<*> :body attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'button $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn button (attrs & children) (<*> :button attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'canvas $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn canvas (attrs & children) (<*> :canvas attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'code $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn code (attrs & children) (<*> :code attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'div $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn div (attrs & children) (<*> :div attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'h1 $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn h1 (attrs & children) (<*> :h1 attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'h2 $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn h2 (attrs & children) (<*> :h2 attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'h3 $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn h3 (attrs & children) (<*> :h3 attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'head $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn head (attrs & children) (<*> :head attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'html $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn html (attrs & children) (<*> :html attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'img $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn img (attrs & children) (<*> :img attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'input $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defmacro input (attrs & children)
            quasiquote $ <*> :input (~ attrs) (~@ children)
          :examples $ []
          :schema $ quote $ Macro (Expr Dynamic)
            & $ Expr Dynamic
            -> $ Expr Dynamic
        'link $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn link (attrs & children) (<*> :link attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'make-page $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn make-page (raw-resources)
            let
                normalized-resources $ if (map? raw-resources)
                  match (get raw-resources :content)
                    (:some raw-content)
                      if (nil? raw-content) (dissoc raw-resources :content)
                        assoc raw-resources :content $ normalize-legacy-value raw-content
                    (:none) raw-resources
                  , raw-resources
                resources $ decode-map-as normalized-resources stir-template.schema/StirPageResources
              doctype-html $ html ({})
                <*> :head ({})
                  let
                      t $ .unwrap-or (:title resources) |
                    title $ {} $ :innerHTML t
                  .fold (:icon resources)
                    fn () $ []
                    fn (icon)
                      [] $ link $ {} (:rel |icon) (:type |image/png) (:href icon)
                  .fold (:manifest resources)
                    fn () $ []
                    fn (manifest)
                      [] $ link $ {} (:rel |manifest) (:href manifest)
                  <*> :meta $ {} $ :charset |utf8
                  <*> :meta $ {} (:name |viewport)
                    :content $ .unwrap-or (:viewport resources) "|width=device-width, initial-scale=1, maximum-scale=1.0, user-scalable=no"
                  .fold (:ssr resources)
                    fn () $ []
                    fn (ssr)
                      [] $ <*> :meta $ {} (:class ssr)
                  ->
                    .unwrap-or (:styles resources) ([])
                    .map $ fn (path)
                      link $ {} (:rel |stylesheet) (:type |text/css) (:href path)
                  ->
                    .unwrap-or (:inline-styles resources) ([])
                    .map $ fn (content)
                      style $ {} $ :innerHTML content
                  ->
                    .unwrap-or (:scripts resources) ([])
                    mapcat $ fn (source)
                      match source
                        (String path)
                          [] $ script $ {} (:src path)
                        (stir-template.schema/StirScriptResource resource)
                          let
                              script-type $ .unwrap-or (:type resource) :script
                              module? $ = script-type :module
                            if
                              or module? $ = script-type :script
                              [] $ script $ let
                                  base $ {} $ :src (:src resource)
                                  attrs $ if module? (assoc base :type |module) base
                                if
                                  .unwrap-or (:defer? resource) false
                                  assoc attrs :defer |defer
                                  , attrs
                              do (println "|[Shell Page]: unknown script type" script-type) ([])
                body ({})
                  match (:content resources)
                    (:some content)
                      match content
                        (String html)
                          div $ {} (:class-name |app) (:innerHTML html)
                        _ content
                    (:none) ([])
                  .fold (:inline-html resources)
                    fn () $ []
                    fn (content)
                      [] $ div $ {} (:innerHTML content)
                  .fold (:append-html resources)
                    fn () $ []
                    fn (content)
                      [] $ div $ {} (:innerHTML content)
          :examples $ []
          :schema $ quote $ Fn Resources (-> String) (:generics Resources) (:features :io) (:open :decode)
          :tests $ []
            %{} 'TestEntry (:name |renders-page-resources)
              :code $ quote $ let
                  page $ make-page $ {} (:content |CONTENT)
                    :styles $ [] |/a.css
                    :inline-styles $ [] |.a{color:red;}
                    :scripts $ [] |/a.js $ {} (:src |/m.js) (:type :module) (:defer? true)
                assert= 2 $ .len $ split page |/a.css
                assert= 2 $ .len $ split page |.a{color:red;}
                assert= 2 $ .len $ split page |/a.js
                assert= 2 $ .len $ split page |/m.js
                assert= 2 $ .len $ split page |CONTENT
              :tags $ #{} :unit
            %{} 'TestEntry (:name |normalizes-legacy-content-before-decode)
              :code $ quote $ let
                  page $ make-page $ {}
                    :content $ {} (:name :div)
                      :children $ [] None |ok $ [] |a None |b
                assert= 2 $ .len $ split page |<div>okab</div>
              :tags $ #{} :unit
        'meta $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn meta (attrs & children) (<*> :meta attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'script $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn script (attrs & children) (<*> :script attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'span $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn span (attrs & children) (<*> :span attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'style $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn style (attrs & children) (<*> :style attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'textarea $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn textarea (attrs & children) (<*> :textarea attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
        'title $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn title (attrs & children) (<*> :title attrs & children)
          :examples $ []
          :schema $ quote $ Fn Attrs
            & $ JsNullish TypedLegacyValue
            -> $ Map Tag TypedLegacyValue
            :generics Attrs
      :ns $ %{} 'NsEntry (:doc |)
        :code $ quote $ ns stir-template.alias
          :require $ stir-template.core :refer $ <*> doctype-html TypedLegacyValue normalize-legacy-value
    'stir-template.core $ %{} 'FileEntry
      :defs $ {}
        '<*> $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defmacro <*> (tag-name attrs & children)
            quasiquote $ &let
              attrs-value $ stir-template.core/normalize-html-attrs $ ~ attrs
              &let
                children-value $ stir-template.core/normalize-html-children $ [] (~@ children)
                {}
                  :name $ ~ tag-name
                  :attrs attrs-value
                  :children children-value
          :examples $ []
          :schema $ quote $ Macro (Expr Dynamic) (Expr Dynamic)
            & $ Expr Dynamic
            -> $ Expr Dynamic
        'HtmlElement $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defstruct HtmlElement (:name Tag)
            :attrs $ Map Tag TypedLegacyValue
            :style $ Map Tag TypedLegacyValue
            :children $ List TypedLegacyValue
          :examples $ []
          :schema $ quote StructDef
        'HtmlNode $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion HtmlNode HtmlElement HtmlText
          :examples $ []
          :schema $ quote UnionDef
        'HtmlText $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion HtmlText String Number Bool
          :examples $ []
          :schema $ quote UnionDef
        'TypedHtmlElement $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defstruct TypedHtmlElement (:name Tag)
            :attrs $ Map Tag TypedHtmlValue
            :style $ Map Tag TypedHtmlValue
            :children $ List TypedHtmlNode
          :examples $ []
          :schema $ quote StructDef
        'TypedHtmlNode $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion TypedHtmlNode TypedHtmlElement String Number Bool
          :examples $ []
          :schema $ quote UnionDef
        'TypedHtmlValue $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion TypedHtmlValue String Number Bool Tag
          :examples $ []
          :schema $ quote UnionDef
        'TypedLegacyValue $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion TypedLegacyValue String Number Bool Tag (List TypedLegacyValue) (Map Tag TypedLegacyValue)
          :examples $ []
          :schema $ quote UnionDef
        'child->strings $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn child->strings (child)
            if (list? child)
              .map
                decode-map-as child $ List Dynamic
                , element->string
              [] $ element->string child
          :examples $ []
          :schema $ quote $ Fn T
            -> $ List String
            :generics T
            :features :io
            :open :decode
        'doctype-html $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn doctype-html (& args)
            &str:concat "|<!DOCTYPE html>" $ -> args (.map element->string) (join-string |)
          :examples $ []
          :schema $ quote $ Fn (& T) (-> String) (:generics T) (:features :io)
        'element->string $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn element->string (element)
            match (read-html-node element)
              (:none) |
              (:some node) (render-node node)
          :examples $ []
          :schema $ quote $ Fn T (-> String) (:generics T) (:features :io)
          :tests $ []
            %{} 'TestEntry (:name |preserves-inline-content-precedence)
              :code $ quote $ do
                assert= |<div>child</div> $ element->string $ {} (:name :div)
                  :attrs $ {} (:innerHTML None) (:inner-text |ignored)
                  :children $ [] |child
                assert= |<div>&lt;&amp;&gt;</div> $ element->string $ {} (:name :div)
                  :attrs $ {} $ :inner-text |<&>
                  :children $ [] |ignored
                assert= |<div></div> $ element->string $ {} (:name :div)
                  :attrs $ {} $ :innerHTML |
                  :children $ [] |ignored
            %{} 'TestEntry (:name |text-and-raw-html-keep-rendering-contracts)
              :code $ quote $ do
                assert= |false $ element->string false
                assert= |0 $ element->string 0
                assert= |&lt;&amp;&gt; $ element->string |<&>
                assert= |<div>false</div> $ element->string $ {} (:name :div)
                  :attrs $ {} $ :inner-text false
                assert= |<div><b>raw</b></div> $ element->string $ {} (:name :div)
                  :attrs $ {} (:innerHTML |<b>raw</b>) (:inner-text |ignored)
                assert= |<div>child</div> $ element->string $ {} (:name :div)
                  :attrs $ {} (:innerHTML None) (:inner-text |ignored)
                  :children $ [] |child
                assert= None $ text->html None
            %{} 'TestEntry (:name |literal-backslash-textarea-and-attribute)
              :code $ quote $ do
                assert=
                  str |title= $ &str:escape |a\nb
                  props->string $ {} $ :title |a\nb
                assert=
                  str "|<textarea value=" (&str:escape |a\nb) |> |a\nb |</textarea>
                  element->string $ {} (:name :textarea)
                    :attrs $ {} $ :value |a\nb
              :tags $ #{} :unit
            %{} 'TestEntry (:name |normalizes-nested-children-and-attrs)
              :code $ quote $ do
                assert= |<div>ab</div> $ element->string $ {} (:name :div)
                  :children $ [] $ [] |a None |b
                assert= |<div><span>ok</span></div> $ element->string $ {} (:name :div)
                  :children $ [] $ {} (:name :span)
                    :attrs $ {} (:innerHTML None) (:inner-text |ignored)
                    :children $ [] None |ok
              :tags $ #{} :unit
        'ensure-string $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn ensure-string (x)
            cond
                string? x
                , x
              (tag? x) (to-string x)
              true $ str x
          :examples $ []
          :schema $ quote $ Fn T (-> String) (:generics T) (:open :reflect)
        'entry->string $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn entry->string (entry)
            let
                k $ :key entry
                v $ :value entry
              str
                prop->attr $ to-string k
                , |= $ &str:escape $ cond
                    = k :style
                    style->string $ decode-map-as v $ Map Tag Dynamic
                  (bool? v) (str v)
                  (number? v) (str v)
                  (tag? v) (to-string v)
                  (string? v) (escape-html v)
                  true $ str v
          :examples $ []
          :schema $ quote $ Fn (MapEntry Tag V) (-> String) (:generics V) (:features :io) (:open :reflect)
        'escape-html $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn escape-html (text)
            match (nil->option text)
              (:none) |
              (:some raw)
                match
                  try-decode-map-as raw $ Option String
                  (:ok opt)
                    match opt
                      (:none) |
                      (:some content)
                        -> content (&str:replace |& |&amp;) (&str:replace "|\"" |&quot;) (&str:replace |< |&lt;) (&str:replace |> |&gt;)
                  _ $ raise "|HTML escaping expected a String or Option String"
          :examples $ []
          :schema $ quote $ Fn T (-> String) (:generics T) (:open :decode)
          :tests $ []
            %{} 'TestEntry (:name |nil-and-string-escaping)
              :code $ quote $ do
                assert= | $ escape-html None
                assert= |&lt;&amp;&gt;&quot; $ escape-html "|<&>\""
              :tags $ #{} :unit
            %{} 'TestEntry (:name |literal-backslash-and-newline)
              :code $ quote $ do
                assert= |a\nb $ escape-html |a\nb
                assert= "|a\nb" $ escape-html "|a\nb"
              :tags $ #{} :unit
        'escape-inline-text $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn escape-inline-text (text)
            -> text (&str:replace |& |&amp;) (&str:replace |> |&gt;) (&str:replace |< |&lt;)
          :examples $ []
          :schema $ quote $ Fn String (-> String)
        'legacy-absent? $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn legacy-absent? (x)
            if (nil? x) true $ match
              try-decode-map-as x $ Option Unit
              (:ok opt) (.none? opt)
              (:err _) false
          :examples $ []
          :schema $ quote $ Fn T (-> Bool) (:generics T) (:open :decode)
        'normalize-html-attrs $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn normalize-html-attrs (attrs)
            if (legacy-absent? attrs) ({})
              if (map? attrs)
                let
                    drop-inner-text? $ match (get attrs :innerHTML)
                      (:some v) (legacy-absent? v)
                      (:none) false
                    base $ if drop-inner-text? (dissoc attrs :inner-text) attrs
                    init $ {}
                    cleaned $ foldl (map-entries base) init $ fn (acc entry)
                      let
                          v $ :value entry
                        if (legacy-absent? v) acc $ assoc acc (:key entry) (normalize-legacy-value v)
                  decode-map-as cleaned $ Map Tag TypedLegacyValue
                raise "|a map for attrs"
          :examples $ []
          :schema $ quote $ Fn T
            -> $ Map Tag TypedLegacyValue
            :generics T
            :open :decode
        'normalize-html-children $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn normalize-html-children (children)
            if (list? children)
              let
                  init $ []
                  cleaned $ foldl children init $ fn (acc c)
                    if (legacy-absent? c) acc $ conj acc $ normalize-legacy-value c
                decode-map-as cleaned $ List TypedLegacyValue
              raise "|a list for children"
          :examples $ []
          :schema $ quote $ Fn T
            -> $ List TypedLegacyValue
            :generics T
            :open :decode
        'normalize-legacy-value $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn normalize-legacy-value (value)
            cond
                list? value
                let
                    init $ []
                    cleaned $ foldl value init $ fn (acc item)
                      if (legacy-absent? item) acc $ conj acc $ normalize-legacy-value item
                  decode-map-as cleaned TypedLegacyValue
              (map? value)
                let
                    drop-inner-text? $ match (get value :innerHTML)
                      (:some v) (legacy-absent? v)
                      (:none) false
                    base $ if drop-inner-text? (dissoc value :inner-text) value
                    init $ {}
                    cleaned $ foldl (map-entries base) init $ fn (acc entry)
                      let
                          v $ :value entry
                        if (legacy-absent? v) acc $ assoc acc (:key entry) (normalize-legacy-value v)
                  decode-map-as cleaned TypedLegacyValue
              true $ decode-map-as value TypedLegacyValue
          :examples $ []
          :schema $ quote $ Fn T (-> TypedLegacyValue) (:generics T) (:open :decode)
        'prop->attr $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn prop->attr (x)
            when (includes? x |?) (println "|[Respo] warning: property contains `?` in" x)
            case x (|class-name |class) (|tab-index |tabindex) (|read-only |readonly) (x x)
          :examples $ []
          :schema $ quote $ Fn String (-> String) (:features :io)
        'props->string $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn props->string (props)
            -> (map-entries props) (.map entry->string) (join-string "| ")
          :examples $ []
          :schema $ quote $ Fn (Map Tag V) (-> String) (:generics V) (:features :io)
          :tests $ [] $ %{} 'TestEntry (:name |typed-attributes)
            :code $ quote $ do
              assert= "|title=\"&lt;&amp;&gt;\"" $ props->string $ {} (:title |<&>)
              assert= "|disabled=\"true\"" $ props->string $ {} (:disabled true)
        'read-html-node $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn read-html-node (element)
            cond
                nil? element
                , None
              (map? element)
                Some $ HtmlElement :name
                  decode-map-as
                    .unwrap-or (get element :name) :unknown
                    , Tag
                  , :attrs
                    normalize-html-attrs $ .unwrap-or (get element :attrs) ({})
                    , :style
                      normalize-html-attrs $ .unwrap-or (get element :style) ({})
                      , :children $ normalize-html-children
                        .unwrap-or (get element :children) ([])
              true $ match (try-decode-map-as element stir-template.core/HtmlText)
                (:ok text) (Some text)
                (:err _)
                  raise $ str "|Unknown element: " $ to-lispy-string element
          :examples $ []
          :schema $ quote $ Fn T
            -> $ Option HtmlNode
            :generics T
            :open :decode
        'render-element $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn render-element (element)
            let
                name-value $ :name element
                tag-name $ to-string name-value
                attrs $ :attrs element
                styles $ :style element
                text-inside $ if (= name-value :textarea)
                  Some $ escape-html $ match (get attrs :value)
                    (:some v) (ensure-string v)
                    (:none) |
                  match (get attrs :innerHTML)
                    (:some html)
                      Some $ ensure-string html
                    (:none)
                      match (get attrs :inner-text)
                        (:some text)
                          Some $ escape-inline-text $ ensure-string text
                        (:none) None
                cleaned-attrs $ let
                    base $ -> attrs (dissoc :innerHTML) (dissoc :inner-text)
                  if (empty? styles) base $ assoc base :style styles
                props-in-string $ props->string cleaned-attrs
                children $ mapcat (:children element) child->strings
              str |< tag-name
                if
                  > (.len props-in-string) 0
                  , "| " |
                , props-in-string |>
                  match text-inside
                    (:some text) text
                    (:none) (join-string children |)
                  , |</ tag-name |>
          :examples $ []
          :schema $ quote $ Fn HtmlElement (-> String) (:features :io) (:open :decode)
        'render-html-text $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn render-html-text (text)
            match text
              (String value) (escape-html value)
              (Number value) (&str value)
              (Bool value) (&str value)
          :examples $ []
          :schema $ quote $ Fn HtmlText (-> String)
        'render-node $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn render-node (node)
            match node
              (HtmlElement element) (render-element element)
              (String text) (render-html-text text)
              (Number number) (render-html-text number)
              (Bool flag) (render-html-text flag)
          :examples $ []
          :schema $ quote $ Fn HtmlNode (-> String) (:features :io)
        'render-typed-node $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn render-typed-node (node)
            element->string $ typed-node-to-legacy node
          :examples $ []
          :schema $ quote $ Fn TypedHtmlNode (-> String) (:features :io)
          :tests $ []
            %{} 'TestEntry (:name |typed-nested-render)
              :code $ quote $ assert= |<div><span>&lt;&amp;&gt;</span>false0</div>
                render-typed-node $ TypedHtmlElement :name :div :attrs ({}) :style ({}) :children $ []
                  TypedHtmlElement :name :span :attrs ({}) :style ({}) :children $ [] |<&>
                  , false 0
            %{} 'TestEntry (:name |typed-raw-html)
              :code $ quote $ assert= |<div><b>raw</b></div>
                render-typed-node $ TypedHtmlElement :name :div :attrs
                  {} $ :innerHTML |<b>raw</b>
                  , :style ({}) :children $ [] |ignored
            %{} 'TestEntry (:name |typed-attributes-and-style)
              :code $ quote $ do
                assert=
                  element->string $ {} (:name :div)
                    :style $ {} $ :font-size 12
                    :children $ [] |content
                  render-typed-node $ TypedHtmlElement :name :div :attrs ({}) :style
                    {} $ :font-size 12
                    , :children $ [] |content
                assert=
                  element->string $ {} (:name :div)
                    :attrs $ {} $ :hidden false
                    :children $ [] |content
                  render-typed-node $ TypedHtmlElement :name :div :attrs
                    {} $ :hidden false
                    , :style ({}) :children $ [] |content
        'style->string $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn style->string (styles)
            -> (map-entries styles)
              .map $ fn (entry)
                let
                    k $ :key entry
                    v $ :value entry
                  str (to-string k) |:
                    if (string? v) (escape-html v) (ensure-string v)
                    , |;
              join-string |
          :examples $ []
          :schema $ quote $ Fn (Map Tag V) (-> String) (:generics V) (:open :reflect)
          :tests $ [] $ %{} 'TestEntry (:name |typed-style)
            :code $ quote $ do
              assert= |color:red; $ style->string $ {} (:color |red)
              assert= |color:&lt;&amp;&gt;; $ style->string $ {} (:color |<&>)
              let
                  css $ style->string stir-template.ui/expand
                assert= true $ .includes? css |flex:1;
                assert= true $ .includes? css |overflow:auto;
        'text->html $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn text->html (x)
            if (legacy-absent? x) None $ Some $ escape-inline-text (str x)
          :examples $ []
          :schema $ quote $ Fn T
            -> $ Option String
            :generics T
            :open :reflect
        'typed-node-to-legacy $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn typed-node-to-legacy (node)
            match node
              (TypedHtmlElement element)
                {}
                  :name $ :name element
                  :attrs $ :attrs element
                  :style $ :style element
                  :children $ map (:children element) typed-node-to-legacy
              (String text) text
              (Number number) number
              (Bool flag) flag
          :examples $ []
          :schema $ quote $ Fn TypedHtmlNode (-> TypedLegacyValue)
          :tests $ [] $ %{} 'TestEntry (:name |closed-recursive-output)
            :code $ quote $ do
              assert= |hello $ typed-node-to-legacy |hello
              assert=
                {} (:name :div)
                  :attrs $ {} $ :title |hello
                  :style $ {} $ :width 3
                  :children $ [] false 2
                typed-node-to-legacy $ TypedHtmlElement :name :div :attrs
                  {} $ :title |hello
                  , :style
                    {} $ :width 3
                    , :children $ [] false 2
      :ns $ %{} 'NsEntry (:doc |)
        :code $ quote $ ns stir-template.core
    'stir-template.main $ %{} 'FileEntry
      :defs $ {}
        'main! $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn main! () (render-page) (echo |Started) &unit
          :examples $ []
          :schema $ quote $ Fn (-> Unit) (:features :io)
        'on-error $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn on-error (message) (; draw-error-message message) &unit
          :examples $ []
          :schema $ quote $ Fn String (-> Unit)
        'reload! $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn reload! () (echo |Reload!) (render-page)
          :examples $ []
          :schema $ quote $ Fn (-> Unit) (:features :io)
        'render-page $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn render-page ()
            echo $ doctype-html
              head $ {}
              body
                {} $ :style ui/global
                div ({})
                  div $ {} (:class "|DEMO DE") (:inner-text |demo)
                  textarea $ {} $ :value |1
                  input $ {} $ :value |A
                  input $ {} $ :value "|b l a n k"
                  a $ {} $ :href |http://demo.com
            echo $ make-page $ {} (:content |CONTENT)
            echo $ make-page $ {}
              :content $ div $ {} (:class "|DEMO DE") (:inner-text |demo)
            echo $ doctype-html $ span ({})
              span $ {}
              span $ {}
              , 1 |demo "|with space<>"
            , &unit
          :examples $ []
          :schema $ quote $ Fn (-> Unit) (:features :io)
      :ns $ %{} 'NsEntry (:doc |)
        :code $ quote $ ns stir-template.main
          :require
            stir-template.core :refer $ doctype-html <*>
            stir-template.alias :refer $ make-page body head div textarea input button span a
            stir-template.ui :as ui
    'stir-template.schema $ %{} 'FileEntry
      :defs $ {}
        'ScriptSource $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion ScriptSource String stir-template.schema/StirScriptResource
          :examples $ []
          :schema $ quote UnionDef
        'StirPageResources $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defstruct StirPageResources
            :title $ Option String
            :icon $ Option String
            :manifest $ Option String
            :viewport $ Option String
            :ssr $ Option String
            :styles $ Option $ List String
            :inline-styles $ Option $ List String
            :scripts $ Option $ List stir-template.schema/ScriptSource
            :content $ Option stir-template.core/TypedLegacyValue
            :inline-html $ Option String
            :append-html $ Option String
          :examples $ []
          :schema $ quote StructDef
        'StirScriptResource $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defstruct StirScriptResource
            :type $ Option Tag
            :src String
            :defer? $ Option Bool
          :examples $ []
          :schema $ quote StructDef
      :ns $ %{} 'NsEntry (:doc |)
        :code $ quote $ ns stir-template.schema
          :require $ stir-template.core :refer $ TypedLegacyValue
    'stir-template.ui $ %{} 'FileEntry
      :defs $ {}
        'StyleValue $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defunion StyleValue String Number Tag
          :examples $ []
          :schema $ quote UnionDef
        'button $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def button
            {} (:min-width |80px) (:line-height |30px) (:border-radius |16px) (:font-size |14px) (:text-align |center)
              :border $ str "|1px solid " $ hsl 200 100 76
              :color $ hsl 200 100 76
              :cursor |pointer
              :display |inline-block
              :padding "|0 8px"
              :outline :none
              :vertical-align :top
              :background-color :white
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'center $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def center
            {} (:display |flex) (:flex-direction |column) (:justify-content |center) (:align-items |center)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'column $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def column
            {} (:display |flex) (:align-items |stretch) (:flex-direction |column)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'column-dispersive $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def column-dispersive
            {} (:display |flex) (:align-items |center) (:justify-content |space-around) (:flex-direction |column)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'column-evenly $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def column-evenly
            {} (:display |flex) (:align-items |center) (:justify-content |space-evenly) (:flex-direction |column)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'column-parted $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def column-parted
            {} (:display :flex) (:align-items :stretch) (:justify-content :space-between) (:flex-direction :column)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'default-fonts $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def default-fonts "|Hind,Verdana,'Hiragino Sans GB','WenQuanYi Micro Hei','Microsoft Yahei',sans-serif"
          :examples $ []
          :schema $ quote String
        'expand $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def expand
            {} (:flex 1) (:overflow :auto)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'flex $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def flex
            {} $ :flex 1
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'font-code $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def font-code "|Source Code Pro, Menlo, Ubuntu Mono, Consolas, monospace"
          :examples $ []
          :schema $ quote String
        'font-fancy $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def font-fancy "|Josefin Sans, Helvetica neue, Arial, sans-serif"
          :examples $ []
          :schema $ quote String
        'font-normal $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def font-normal "|Hind, Helvatica, Arial, sans-serif"
          :examples $ []
          :schema $ quote String
        'fullscreen $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def fullscreen
            {} (:position |absolute) (:left |0px) (:top |0px) (:width |100%) (:height |100%) (:overflow :auto)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'global $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def global
            {} (:line-height |2) (:font-size |14px) (:font-family default-fonts)
              :color $ hsl 0 0 20
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'hsl $ %{} 'CodeEntry (:doc |)
          :code $ quote $ defn hsl (h s l & args)
            if (empty? args) (str "|hsl(" h "|, " s "|%, " l "|%)")
              &let
                a $ .unwrap $ first args
                str "|hsl(" h "|, " s "|%, " l "|%, " a "|)"
          :examples $ []
          :schema $ quote $ Fn Number Number Number (& Number) (-> String)
        'input $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def input
            .merge global $ {} (:border :none) (:outline :none)
              :border $ str "|1px solid " $ hsl 0 0 80
              :border-radius |4px
              :font-size |14px
              :padding "|8px 8px"
              :min-width |120px
              :line-height |16px
              :height |32px
              :font-family default-fonts
              :vertical-align :top
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'link $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def link
            {}
              :color $ hsl 200 100 76
              :text-decoration :underline
              :user-select :no-select
              :height |24px
              :line-height |24px
              :margin |4px
              :display :inline-block
              :cursor :pointer
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'row $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def row
            {} (:display |flex) (:align-items |stretch) (:flex-direction |row)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'row-center $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def row-center
            {} (:display |flex) (:align-items |center) (:justify-content |center) (:flex-direction |row)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'row-dispersive $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def row-dispersive
            {} (:display |flex) (:align-items |center) (:justify-content |space-around) (:flex-direction |row)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'row-evenly $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def row-evenly
            {} (:display |flex) (:align-items |center) (:flex-direction |row) (:justify-content |space-evenly)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'row-middle $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def row-middle
            {} (:display :flex) (:align-items :center) (:justify-content :flex-start) (:flex-direction :row)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'row-parted $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def row-parted
            {} (:display |flex) (:align-items |center) (:justify-content |space-between) (:flex-direction |row)
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'select $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def select
            {} (:height |32px) (:outline :none) (:font-size |14px) (:min-width |120px)
              :border $ str "|1px solid " $ hsl 0 0 80
              :border-radius |4px
              :font-family default-fonts
              :vertical-align :top
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'text-label $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def text-label
            {} (:line-height |32px) (:font-size |14px)
              :color $ hsl 0 0 20
              :display :inline-block
              :vertical-align :top
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
        'textarea $ %{} 'CodeEntry (:doc |)
          :code $ quote $ def textarea
            {} (:outline :none) (:border :none) (:font-size |14px) (:font-family default-fonts)
              :border $ str "|1px solid " $ hsl 0 0 80
              :border-radius |4px
              :padding |8px
              :min-width |240px
              :vertical-align :top
          :examples $ []
          :schema $ quote $ Map Tag StyleValue
      :ns $ %{} 'NsEntry (:doc |)
        :code $ quote $ ns stir-template.ui
