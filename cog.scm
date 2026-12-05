(define package-name 'ghosterm)
(define version "0.1.0")

(define dependencies
  '((#:name expansions #:git-url "https://github.com/waddie/expansions.hx")))

(define dylibs
  '((#:name "ghosterm"
     #:urls
     ((#:platform "x86_64-windows"
       #:url "https://github.com/quantonganh/ghosterm.hx/releases/download/v0.1.0/ghosterm-windows-x86_64.dll")
      (#:platform "x86_64-macos"
       #:url "https://github.com/quantonganh/ghosterm.hx/releases/download/v0.1.0/libghosterm-macos-x86_64.dylib")
      (#:platform "aarch64-macos"
       #:url "https://github.com/quantonganh/ghosterm.hx/releases/download/v0.1.0/libghosterm-macos-aarch64.dylib")
      (#:platform "x86_64-linux"
       #:url "https://github.com/quantonganh/ghosterm.hx/releases/download/v0.1.0/libghosterm-linux-x86_64.so")
      (#:platform "aarch64-linux"
       #:url "https://github.com/quantonganh/ghosterm.hx/releases/download/v0.1.0/libghosterm-linux-aarch64.so")))))
