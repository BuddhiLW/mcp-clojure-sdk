(ns io.modelcontext.clojure-sdk.propolis-contract-test
  "The server's results checked against propolis.mcp.schema, and the error
  codes against propolis.core.errors."
  (:require [clojure.test :refer [deftest is testing]]
            [io.modelcontext.clojure-sdk.mcp.errors :as mcp.errors]
            [io.modelcontext.clojure-sdk.server :as server]
            [malli.core :as m]
            [propolis.core.errors :as errors]
            [propolis.mcp.schema :as schema]))

(defn- valid? [contract revision value]
  (m/validate (schema/schema-for contract revision) value))

(def tool-with-output
  {:name "calc", :inputSchema {:type "object"}, :outputSchema {:type "object"}})

(deftest call-tool-results-are-valid-on-2025-06-18
  (testing "a map or :structuredContent answer carries it as an object"
    (doseq [response [{:result 42}
                      {:content [{:type "text", :text "x"}], :structuredContent {:n 1}}]]
      (testing (pr-str response)
        (let [result (server/coerce-tool-response tool-with-output response)]
          (is (valid? :call-tool-result "2025-06-18" result))
          (is (map? (:structuredContent result)))))))
  (testing "content blocks carry no structuredContent: none was given, and
            {\"result\" content} cannot conform to the tool's outputSchema"
    (doseq [response [{:type "text", :text "42"}
                      [{:type "text", :text "a"} {:type "text", :text "b"}]
                      {:content [{:type "text", :text "x"}]}]]
      (testing (pr-str response)
        (let [result (server/coerce-tool-response tool-with-output response)]
          (is (valid? :call-tool-result "2025-06-18" result))
          (is (not (contains? result :structuredContent)))))))
  (testing "a tool without an outputSchema carries no structuredContent"
    (let [result (server/coerce-tool-response {:name "t"} {:type "text", :text "x"})]
      (is (valid? :call-tool-result "2024-11-05" result))
      (is (not (contains? result :structuredContent))))))

(deftest not-found-codes-follow-mcp
  (is (= (errors/code-of :jsonrpc/invalid-params) (:code (mcp.errors/by-key :tool-not-found))))
  (is (= (errors/code-of :jsonrpc/invalid-params) (:code (mcp.errors/by-key :prompt-not-found))))
  (is (= (errors/code-of :mcp/resource-not-found) (:code (mcp.errors/by-key :resource-not-found))))
  (is (not-any? #(contains? (mcp.errors/by-key %) :propolis/error)
                [:tool-not-found :prompt-not-found :resource-not-found])))
