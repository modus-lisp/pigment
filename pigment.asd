;;;; pigment.asd — pure Common Lisp image codecs to RGBA.
(asdf:defsystem "pigment"
  :description "Pure-CL image codecs: PNG/GIF/JPEG/WebP/SVG and data: URIs
decoded to a straight-alpha RGBA IMG struct.  No FFI, no libpng/libjpeg.
Standalone — depends only on the sibling pure-CL codecs (scribe/stencil for
SVG, webp-pure for WebP, cram for PNG zlib inflate)."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("scribe" "stencil" "webp-pure" "cram")
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "jpeg")
                             (:file "image")
                             (:file "png-write"))))
  :in-order-to ((test-op (test-op "pigment/test"))))

(asdf:defsystem "pigment/test"
  :description "The decode gate: the smallest real PNG, GIF, JPEG and SVG, each
checked down to the pixel, and nonsense input returning NIL."
  :depends-on ("pigment")
  :components ((:module "inspect" :components ((:file "decode-gate"))))
  ;; RUN signals an error on a failure: test-op ignores what PERFORM returns.
  :perform (test-op (o c) (uiop:symbol-call '#:pigment.decode-gate '#:run)))
