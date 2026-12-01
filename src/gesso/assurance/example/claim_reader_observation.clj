(ns gesso.assurance.example.claim-reader-observation
  "Independent expected reader surface for the selected Claim observations.
   The local controls carry presentation only; no form or operation authority."
  (:require [clojure.xml :as xml])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(def local-controls-html
  (str "<div id=\"claim-local-controls\"><label for=\"claim-selected-request\">Selected request</label>"
       "<select id=\"claim-selected-request\"><option value=\"none\">None</option><option value=\"r1\">Request r1</option></select>"
       "<label for=\"claim-local-note\">Local note</label><input type=\"text\" id=\"claim-local-note\"/>"
       "<div id=\"claim-local-scroll\" style=\"height:80px;overflow:auto\"><div id=\"claim-scroll-anchor\" style=\"height:240px\">Request r1</div></div></div>"))

(defn- parse [^String text]
  (xml/parse (ByteArrayInputStream. (.getBytes text StandardCharsets/UTF_8))))

(defn expected-fragment [target status helper]
  {:tag :section :attrs {:id target}
   :content [{:tag :span :attrs {:data-field "status"} :content [status]}
             {:tag :span :attrs {:data-field "helper"} :content [helper]}
             (parse local-controls-html)]})
