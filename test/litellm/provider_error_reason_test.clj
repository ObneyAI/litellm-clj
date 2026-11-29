(ns litellm.provider-error-reason-test
  "The provider's HTTP error reason must survive into the thrown ex-data as a
  sanitized :provider-error map, without changing any existing :type."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [cheshire.core :as json]
            [litellm.errors :as errors]))

(defn- fixture-body [name]
  (slurp (io/file "test/fixtures/provider_errors" name)))

(defn- thrown-ex-data
  "Build the error exactly as wrap-http-errors does: body parsed with keyword keys."
  [status body-str]
  (let [body (try (json/parse-string body-str true) (catch Exception _ body-str))]
    (ex-data (errors/http-status->error status "openrouter" "msg"
                                        :provider-code status :body body))))

(deftest routing-filter-404-keeps-type-and-adds-reason
  (let [data (thrown-ex-data 404 (fixture-body "openrouter-404-routing-filter.json"))]
    (is (= :litellm/model-not-found (:type data)))
    (is (= 404 (:http-status data)))
    (is (str/starts-with? (get-in data [:provider-error :message])
                          "No endpoints found that can handle the requested parameters"))
    (is (= "Filter by Parameters" (get-in data [:provider-error :failed-routing-step])))))

(deftest provider-returned-400-carries-upstream-message
  (let [data (thrown-ex-data 400 (fixture-body "openrouter-400-provider-returned-error.json"))
        pe (:provider-error data)]
    (is (= :litellm/invalid-request (:type data)))
    (is (= "Provider returned error" (:message pe)))
    (is (= "Google" (:provider-name pe)))
    (is (str/includes? (:upstream-message pe) "limit: 16 parameters with unions"))
    (testing "the full raw body is not carried"
      (is (not (str/includes? (pr-str data) "previous_errors")))
      (is (not (str/includes? (pr-str data) "request_id"))))))

(deftest plain-404-is-unchanged
  (doseq [body ["" nil "<html>Not Found</html>" "not json"]]
    (let [data (thrown-ex-data 404 (or body ""))
          data2 (ex-data (errors/http-status->error 404 "p" "m" :provider-code 404 :body body))]
      (is (= {:type :litellm/model-not-found :http-status 404 :provider-code 404}
             (select-keys data [:type :http-status :provider-code])))
      (is (not (contains? data :provider-error)))
      (is (not (contains? data2 :provider-error))))))

(deftest sensitive-fields-never-leak
  (let [body (json/generate-string
              {:error {:message "bad"
                       :authorization "Bearer sk-SECRET"
                       :headers {:Authorization "Bearer sk-SECRET"}
                       :metadata {:api_key "sk-SECRET"
                                  :provider_name "X"
                                  :raw (json/generate-string
                                        {:error {:message "upstream"}
                                         :authorization "Bearer sk-SECRET"})}}
                       :request {:messages [{:content "private prompt"}]}})]
    (doseq [status [400 404 500]]
      (let [data (thrown-ex-data status body)]
        (is (not (str/includes? (pr-str data) "sk-SECRET")) (str status))
        (is (not (str/includes? (pr-str data) "private prompt")) (str status))))))

(deftest long-strings-are-truncated
  (let [data (thrown-ex-data 400 (json/generate-string
                                  {:error {:message (apply str (repeat 2000 "a"))}}))]
    (is (< 400 (count (get-in data [:provider-error :message])) 521))))
