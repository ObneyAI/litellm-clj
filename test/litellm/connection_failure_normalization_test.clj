(ns litellm.connection-failure-normalization-test
  (:require [clojure.test :refer [deftest is testing]]
            [hato.client :as http]
            [litellm.errors :as errors]
            [litellm.providers.openrouter :as openrouter])
  (:import [java.io EOFException IOException]
           [java.net ConnectException SocketTimeoutException]
           [java.net.http HttpTimeoutException]
           [java.util.concurrent CompletableFuture ExecutionException]
           [javax.net.ssl SSLException]))

(defn thrown-by [effect]
  (try (errors/wrap-http-errors "controlled-provider" effect)
       nil
       (catch Throwable error error)))

(def dropped-connections
  [[:eof #(EOFException. "EOF reached while reading")]
   [:rst-stream #(IOException. "Received RST_STREAM: Protocol error")]
   [:refused #(ConnectException. "Connection refused")]
   [:ssl #(SSLException. "controlled ssl failure")]])

(deftest dropped-connection-is-a-connection-error-direct-and-asynchronous
  (doseq [[label make] dropped-connections
          [form wrap] [[:direct identity]
                       [:asynchronous #(ExecutionException. ^Throwable %)]]]
    (testing (str (name label) " " (name form))
      (let [data (ex-data (thrown-by #(throw (wrap (make)))))]
        (is (= :litellm/connection-error (:type data)))
        (is (true? (:recoverable? data)))
        (is (= "controlled-provider" (:provider data)))
        (is (not-any? #(contains? data %) [:http-status :model :resolved-model :usage]))))))

(deftest asynchronous-timeouts-keep-timeout-meaning
  (doseq [original [(HttpTimeoutException. "controlled timeout")
                    (SocketTimeoutException. "controlled socket timeout")]]
    (let [data (ex-data (thrown-by #(throw (ExecutionException. original))))]
      (is (= :litellm/timeout (:type data)) (str (class original)))
      (is (true? (:recoverable? data))))))

(deftest asynchronous-http-status-and-unknown-failures-keep-their-classification
  (doseq [[status type recoverable?] [[503 :litellm/server-error true]
                                      [401 :litellm/authentication-error false]]]
    (let [original (ex-info "controlled response"
                            {:status status :headers {}
                             :body "{\"error\":{\"message\":\"controlled response\"}}"})
          data (ex-data (thrown-by #(throw (ExecutionException. original))))]
      (is (= type (:type data)))
      (is (= status (:http-status data)))
      (is (= recoverable? (:recoverable? data)))))
  (let [data (ex-data (thrown-by #(throw (ExecutionException. (IllegalStateException. "controlled unknown")))))]
    (is (= :litellm/provider-error (:type data)))
    (is (false? (:recoverable? data)))))

(deftest openrouter-request-with-dropped-connection-throws-connection-error
  (let [response (doto (CompletableFuture.)
                   (.completeExceptionally (EOFException. "EOF reached while reading")))
        error (with-redefs [http/post (fn [_url _options] response)]
                (try
                  (openrouter/make-request-impl
                   :openrouter
                   {:model "anthropic/claude-sonnet-5" :messages []}
                   nil nil {:api-key "test" :timeout 1000})
                  nil
                  (catch clojure.lang.ExceptionInfo e e)))
        data (ex-data error)]
    (is (= :litellm/connection-error (:type data)))
    (is (true? (:recoverable? data)))
    (is (= "openrouter" (:provider data)))))
