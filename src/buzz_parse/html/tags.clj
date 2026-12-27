(ns buzz-parse.html.tags
  "Tag data copied from lexbor's html/tag_res.h and html/tree_res.h (Apache 2.0)
  by dev/generate.clj. A tag's category is a bit mask: ordinary, special,
  formatting and the scope kinds, per namespace.")

(def ordinary 1)
(def special 2)
(def formatting 4)
(def scope 8)
(def scope-list-item 16)
(def scope-button 32)
(def scope-table 64)

(def html-categories
  {:a 4 :abbr 1 :acronym 1 :address 2 :applet 58 :area 2 :article 2 :aside 2 :audio 1 :b 4 :base 2 :basefont 2 :bdi 1 :bdo 1 :bgsound 2 :big 4 :blink 1 :blockquote 2 :body 2 :br 2 :button 34 :canvas 1 :caption 58 :center 2 :cite 1 :code 4 :col 2 :colgroup 2 :data 1 :datalist 1 :dd 2 :del 1 :details 2 :dfn 1 :dialog 1 :dir 2 :div 2 :dl 2 :dt 2 :em 4 :embed 2 :fieldset 2 :figcaption 2 :figure 2 :font 4 :footer 2 :form 2 :frame 2 :frameset 2 :h1 2 :h2 2 :h3 2 :h4 2 :h5 2 :h6 2 :head 2 :header 2 :hgroup 2 :hr 2 :html 122 :i 4 :iframe 2 :image 2 :img 2 :input 2 :ins 1 :isindex 1 :kbd 1 :keygen 2 :label 1 :legend 1 :li 2 :link 2 :listing 2 :main 2 :map 1 :mark 1 :marquee 58 :menu 2 :meta 2 :meter 1 :multicol 1 :nav 2 :nextid 1 :nobr 4 :noembed 2 :noframes 2 :noscript 2 :object 58 :ol 18 :optgroup 1 :option 1 :output 1 :p 2 :param 2 :picture 1 :plaintext 2 :pre 2 :progress 1 :q 1 :rb 1 :rp 1 :rt 1 :rtc 1 :ruby 1 :s 4 :samp 1 :script 2 :search 2 :section 2 :select 58 :selectedcontent 1 :slot 1 :small 4 :source 2 :spacer 1 :span 1 :strike 4 :strong 4 :style 2 :sub 1 :summary 2 :sup 1 :table 122 :tbody 2 :td 58 :template 122 :textarea 2 :tfoot 2 :th 58 :thead 2 :time 1 :title 2 :tr 2 :track 2 :tt 4 :u 4 :ul 18 :var 1 :video 1 :wbr 2 :xmp 2})

(def svg-categories
  {:altglyph 1 :altglyphdef 1 :altglyphitem 1 :animatecolor 1 :animatemotion 1 :animatetransform 1 :clippath 1 :desc 58 :feblend 1 :fecolormatrix 1 :fecomponenttransfer 1 :fecomposite 1 :feconvolvematrix 1 :fediffuselighting 1 :fedisplacementmap 1 :fedistantlight 1 :fedropshadow 1 :feflood 1 :fefunca 1 :fefuncb 1 :fefuncg 1 :fefuncr 1 :fegaussianblur 1 :feimage 1 :femerge 1 :femergenode 1 :femorphology 1 :feoffset 1 :fepointlight 1 :fespecularlighting 1 :fespotlight 1 :fetile 1 :feturbulence 1 :foreignobject 58 :glyphref 1 :lineargradient 1 :path 1 :radialgradient 1 :svg 1 :textpath 1 :title 58})

(def math-categories
  {:annotation-xml 58 :malignmark 1 :math 1 :mfenced 1 :mglyph 1 :mi 58 :mn 58 :mo 58 :ms 58 :mtext 58})

(def void
  #{:area :base :br :col :embed :hr :img :input :link :meta
    :source :track :wbr})

(def fixname-svg
  {:altglyph :altGlyph :altglyphdef :altGlyphDef :altglyphitem :altGlyphItem :animatecolor :animateColor :animatemotion :animateMotion :animatetransform :animateTransform :clippath :clipPath :feblend :feBlend :fecolormatrix :feColorMatrix :fecomponenttransfer :feComponentTransfer :fecomposite :feComposite :feconvolvematrix :feConvolveMatrix :fediffuselighting :feDiffuseLighting :fedisplacementmap :feDisplacementMap :fedistantlight :feDistantLight :fedropshadow :feDropShadow :feflood :feFlood :fefunca :feFuncA :fefuncb :feFuncB :fefuncg :feFuncG :fefuncr :feFuncR :fegaussianblur :feGaussianBlur :feimage :feImage :femerge :feMerge :femergenode :feMergeNode :femorphology :feMorphology :feoffset :feOffset :fepointlight :fePointLight :fespecularlighting :feSpecularLighting :fespotlight :feSpotLight :fetile :feTile :feturbulence :feTurbulence :foreignobject :foreignObject :glyphref :glyphRef :lineargradient :linearGradient :radialgradient :radialGradient :textpath :textPath})

(def adjust-svg-attributes
  {:attributename :attributeName
   :attributetype :attributeType
   :basefrequency :baseFrequency
   :baseprofile :baseProfile
   :calcmode :calcMode
   :clippathunits :clipPathUnits
   :diffuseconstant :diffuseConstant
   :edgemode :edgeMode
   :filterunits :filterUnits
   :glyphref :glyphRef
   :gradienttransform :gradientTransform
   :gradientunits :gradientUnits
   :kernelmatrix :kernelMatrix
   :kernelunitlength :kernelUnitLength
   :keypoints :keyPoints
   :keysplines :keySplines
   :keytimes :keyTimes
   :lengthadjust :lengthAdjust
   :limitingconeangle :limitingConeAngle
   :markerheight :markerHeight
   :markerunits :markerUnits
   :markerwidth :markerWidth
   :maskcontentunits :maskContentUnits
   :maskunits :maskUnits
   :numoctaves :numOctaves
   :pathlength :pathLength
   :patterncontentunits :patternContentUnits
   :patterntransform :patternTransform
   :patternunits :patternUnits
   :pointsatx :pointsAtX
   :pointsaty :pointsAtY
   :pointsatz :pointsAtZ
   :preservealpha :preserveAlpha
   :preserveaspectratio :preserveAspectRatio
   :primitiveunits :primitiveUnits
   :refx :refX
   :refy :refY
   :repeatcount :repeatCount
   :repeatdur :repeatDur
   :requiredextensions :requiredExtensions
   :requiredfeatures :requiredFeatures
   :specularconstant :specularConstant
   :specularexponent :specularExponent
   :spreadmethod :spreadMethod
   :startoffset :startOffset
   :stddeviation :stdDeviation
   :stitchtiles :stitchTiles
   :surfacescale :surfaceScale
   :systemlanguage :systemLanguage
   :tablevalues :tableValues
   :targetx :targetX
   :targety :targetY
   :textlength :textLength
   :viewbox :viewBox
   :viewtarget :viewTarget
   :xchannelselector :xChannelSelector
   :ychannelselector :yChannelSelector
   :zoomandpan :zoomAndPan})

(def adjust-foreign-attributes
  {:xlink:actuate {:prefix "xlink" :local :actuate :ns :xlink}
   :xlink:arcrole {:prefix "xlink" :local :arcrole :ns :xlink}
   :xlink:href {:prefix "xlink" :local :href :ns :xlink}
   :xlink:role {:prefix "xlink" :local :role :ns :xlink}
   :xlink:show {:prefix "xlink" :local :show :ns :xlink}
   :xlink:title {:prefix "xlink" :local :title :ns :xlink}
   :xlink:type {:prefix "xlink" :local :type :ns :xlink}
   :xml:lang {:prefix "xml" :local :lang :ns :xml}
   :xml:space {:prefix "xml" :local :space :ns :xml}
   :xmlns {:prefix "" :local :xmlns :ns :xmlns}
   :xmlns:xlink {:prefix "xmlns" :local :xlink :ns :xmlns}})
