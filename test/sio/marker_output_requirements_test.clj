(ns sio.marker-output-requirements-test
  "A marker prompt asks for its outputs: the requirements the caller places
   after the request's input values, as the last thing the model reads."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [sio.core :as sio]))

(def ^:private lead
  "Respond with the corresponding output fields, starting with the field ")

(def ^:private tail
  ", and then ending with the marker for `[[ ## completed ## ]]`.")

(defn- requirements [outputs]
  (sio/marker-output-requirements {:outputs outputs}))

(deftest judge-outputs-render-exactly-test
  (is (= (str "Respond with the corresponding output fields, starting with the field "
              "`[[ ## reasoning ## ]]`, then `[[ ## grounded-claims ## ]]` (must be formatted as valid JSON), "
              "then `[[ ## ungrounded-claims ## ]]` (must be formatted as valid JSON), "
              "then `[[ ## band ## ]]` (must be formatted as a valid integer), "
              "then `[[ ## feedback ## ]]`, "
              "and then ending with the marker for `[[ ## completed ## ]]`.")
         (requirements [{:name :reasoning :spec :string}
                        {:name :grounded-claims :spec [:vector :string]}
                        {:name :ungrounded-claims :spec [:vector :string]}
                        {:name :band :spec :int}
                        {:name :feedback :spec :string}]))))

(deftest single-plain-string-output-test
  (is (= (str lead "`[[ ## a ## ]]`" tail)
         (requirements [{:name :a :spec :string}]))))

(deftest each-note-test
  (doseq [[label spec note]
          [["boolean" :boolean " (must be True or False)"]
           ["enum" [:enum "x" "y"] " (must be one of its allowed values, without quotes)"]
           ["integer" :int " (must be formatted as a valid integer)"]
           ["number" :double " (must be formatted as a valid number)"]
           ["map" [:map [:k :string]] " (must be formatted as valid JSON)"]
           ["vector of maps" [:vector [:map [:k :string]]] " (must be formatted as valid JSON)"]]]
    (testing label
      (is (= (str lead "`[[ ## a ## ]]`" note tail)
             (requirements [{:name :a :spec spec}]))))))

(deftest optional-complex-field-keeps-position-and-note-test
  (is (= (str lead "`[[ ## first ## ]]`, then `[[ ## maybe-list ## ]]` (must be formatted as valid JSON), "
              "then `[[ ## last ## ]]`" tail)
         (requirements [{:name :first :spec :string}
                        {:name :maybe-list :spec [:vector :string] :optional true}
                        {:name :last :spec :string}]))))

(deftest no-outputs-returns-nil-test
  (is (nil? (sio/marker-output-requirements {:outputs []})))
  (is (nil? (sio/marker-output-requirements {:inputs [{:name :i :spec :string}]}))))

(deftest interaction-format-note-says-the-value-must-be-valid-json-test
  (let [prompt (sio/spec->prompt {:outputs [{:name :data :spec [:map [:x :string]]}]})]
    (is (str/includes? prompt "# note: the value you produce must be valid JSON"))
    (is (not (str/includes? prompt "respond with valid JSON")))))

(deftest spec-prompt-does-not-include-the-requirements-test
  (is (not (str/includes?
            (sio/spec->prompt {:outputs [{:name :a :spec :string}]})
            "Respond with the corresponding output fields"))))

(deftest number-specs-note-a-valid-number-test
  (doseq [spec [:number 'number?]]
    (testing (pr-str spec)
      (is (= (str lead "`[[ ## n ## ]]` (must be formatted as a valid number)" tail)
             (requirements [{:name :n :spec spec}]))))))
