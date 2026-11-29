(ns litellm.invalid-request-status-test
  "An HTTP 400 keeps its status in the thrown ex-data, like every other HTTP
  status; a locally detected invalid request carries no HTTP status."
  (:require [clojure.test :refer [deftest is]]
            [litellm.errors :as errors]))

(deftest an-http-400-keeps-its-status
  (let [data (ex-data (errors/http-status->error 400 "openrouter" "Bad request"
                                                 :provider-code 400
                                                 :body {:error {:message "bad"}}))]
    (is (= :litellm/invalid-request (:type data)))
    (is (= 400 (:http-status data)))
    (is (= 400 (:provider-code data)))
    (is (not (contains? data :context)))))

(deftest a-local-invalid-request-has-no-http-status
  (let [data (ex-data (errors/invalid-request "Missing :model" :request {:messages []}))]
    (is (= :litellm/invalid-request (:type data)))
    (is (not (contains? data :http-status)))
    (is (= {:request {:messages []} :validation-errors nil} (:context data)))))
