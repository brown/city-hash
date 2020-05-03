(defsystem city-hash
  :name "City Hash"
  :description "CityHash hash functions"
  :long-description
"A Common Lisp implementation of Google's CityHash family of hash functions.
The Lisp algorithm is identical to that of Google's open source C++ code,
release 1.1.1"
  :version "1.8"
  :author "Robert Brown <robert.brown@gmail.com>"
  :license "MIT License.  See the copyright messages in individual files."
  :defsystem-depends-on (com.google.base)
  :depends-on (com.google.base
               nibbles
               #+sbcl sb-rotate-byte
               swap-bytes)
  :in-order-to ((test-op (test-op city-hash/test)))
  :components
  ((:file "package")
   (:fast-unsafe-source-file "city-hash" :depends-on ("package"))))

(defsystem city-hash/test
  :name "City Hash test"
  :description "Test code for package CITY-HASH."
  :version "1.8"
  :author "Robert Brown <robert.brown@gmail.com>"
  :license "MIT License.  See the copyright messages in individual files."
  :depends-on (city-hash hu.dwim.stefil)
  :components
  ((:file "city-hash-test")))

(defmethod perform ((operation test-op) (component (eql (find-system 'city-hash/test))))
  (symbol-call 'city-hash-test 'test-city-hash))
