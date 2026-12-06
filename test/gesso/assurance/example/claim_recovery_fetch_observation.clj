(ns gesso.assurance.example.claim-recovery-fetch-observation
  "Observe the real recovery fetch without awaiting Playwright Response.body."
  (:require [gesso.live.browser.chromium :as chromium]))

(def ^:private install-script
  "() => {
     const original = window.fetch;
     const url = new URL('/operations/request/claim', document.baseURI).href;
     const records = [];
     window.claimRecoveryFetchRecords = records;
     window.fetch = function(input, init) {
       const result = original.apply(this, arguments);
       if (typeof input === 'string' && new URL(input, document.baseURI).href === url &&
           init?.method === 'POST' && new Headers(init.headers).get('x-gesso-recovery-only') === 'true') {
         const record = {requestBody: String(init.body), done: false};
         records.push(record);
         result.then(async response => {
           record.url = response.url;
           record.status = response.status;
           record.cacheControl = response.headers.get('cache-control');
           record.body = await response.clone().text();
         }).catch(error => { record.error = String(error); })
           .finally(() => { record.done = true; });
       }
       return result;
     };
   }")

(defn install! [page]
  (chromium/evaluate page install-script))

(defn body!
  "Require one completed browser fetch correlated to the actual network
   request and response. The wait uses the page's bounded predicate timeout."
  [page url request-body status cache-control]
  (chromium/wait-for-js! page
                        "() => window.claimRecoveryFetchRecords?.some(record => record.done) === true")
  (let [records (vec (chromium/evaluate page "() => window.claimRecoveryFetchRecords"))
        record (first records)
        expected {"url" url "requestBody" request-body "status" status
                  "cacheControl" cache-control "done" true}]
    (when-not (and (= 1 (count records))
                   (nil? (get record "error"))
                   (= expected (select-keys (into {} record) (keys expected)))
                   (string? (get record "body")))
      (throw (ex-info "Recovery fetch body observation did not match the network response."
                      {:expected expected :records records})))
    (get record "body")))
