(ns gesso.assurance.reference-arrow-operations
  "Selected XTDB 2.2.0-beta1 SQL-only Arrow operation stream decoder.
   Use Apache Arrow FlatBuffer metadata accessors, not XTDB's relation or
   operation reader. Interpret selected data buffers directly. Returned
   SQL and nested argument bytes are sensitive internal observations."
  (:require [gesso.assurance.reference-arrow-framing :refer [max-bytes max-rows require! message! field! buffers! offsets! value-bytes! present?]]
            [gesso.assurance.reference-arrow-schema :refer [scalar-kind!]]
            [gesso.assurance.reference-arrow-values :refer [node-count buffer-count value-reader! sql-argument-reader! with-value-budget *allow-evidence-guard-profile?*]]
            [gesso.assurance.reference-document-iid :as iid]
            [gesso.assurance.reference-arrow-put :as put])
  (:import (java.nio ByteBuffer ByteOrder)
           (java.nio.charset StandardCharsets CharacterCodingException)
           (org.apache.arrow.flatbuf Message MessageHeader
                                    Schema RecordBatch Field Type Union UnionMode Endianness Int)))

(def profile :xtdb-2.2.0-beta1/selected-sql-arrow-operations-v1)
(def ^:private base {:profile profile :authority :none :certificate :not-issued})
(defn- sql-schema-leg! [^Field sql]
  (field! sql "sql" Type/Struct_ false 2)
  (field! (.children sql 0) "query" Type/Utf8 false 0)
  (let [^Field args (.children sql 1) nullable? (.nullable args)]
    (field! args "args" Type/Binary nullable? 0)
    nullable?))

(defn- schema! [^Message m ^ByteBuffer body]
  (let [^Schema schema (.header m (Schema.))]
    (require! (and (zero? (.remaining body)) schema (= Endianness/Little (.endianness schema))
                   (= 1 (.fieldsLength schema)) (zero? (.featuresLength schema))
                   (zero? (.customMetadataLength schema))) :unsupported-arrow-schema)
    (let [^Field root (field! (.fields schema 0) "tx-ops" Type/Union false 1)
          ^Union union (.type root (Union.))]
      (require! (and union (= UnionMode/Dense (.mode union)) (zero? (.typeIdsLength union)))
                :unsupported-arrow-union)
      (sql-schema-leg! (.children root 0)))))

(defn- sql-batch-leg! [^RecordBatch batch buffers node start n nullable?]
  (let [nodes (mapv #(let [node (.nodes batch %)] [(.length node) (.nullCount node)]) (range node (+ node 3)))
        _ (require! (and (= [n n n] (mapv first nodes))
                         (= [0 0] (mapv second (subvec nodes 0 2)))
                         (<= -1 (second (peek nodes)) n)) :unsupported-arrow-nodes)
        [^ByteBuffer struct-valid ^ByteBuffer query-valid query-offsets queries
         ^ByteBuffer arg-valid arg-offsets args] (subvec buffers start (+ start 7))]
    (require! (and (zero? (.limit struct-valid)) (zero? (.limit query-valid))
                   (or (zero? (.limit arg-valid)) (= (quot (+ n 7) 8) (.limit arg-valid))))
              :unsupported-arrow-buffer-layout)
    (let [qs (offsets! query-offsets queries n) as (offsets! arg-offsets args n)
          nulls (count (remove #(present? arg-valid %) (range n)))]
      (require! (and (or nullable? (zero? nulls))
                     (or (= -1 (second (peek nodes))) (= nulls (second (peek nodes)))))
                :arrow-null-count-mismatch)
      (mapv (fn [i]
              (let [query (str (.decode (.newDecoder StandardCharsets/UTF_8)
                                        (ByteBuffer/wrap (value-bytes! queries qs i))))
                    arg (value-bytes! args as i)]
                (require! (not (empty? query)) :empty-arrow-query)
                (require! (if (present? arg-valid i) (pos? (alength arg)) (zero? (alength arg)))
                          :unsupported-arrow-argument-slot)
                {:kind :sql :query query :argument-bytes (when (present? arg-valid i) arg)}))
            (range n)))))

(defn- batch! [^Message m ^ByteBuffer body nullable?]
  (let [^RecordBatch batch (.header m (RecordBatch.)) n (.length batch)]
    (require! (and (<= 1 n max-rows) (= 4 (.nodesLength batch))
                   (nil? (.compression batch)) (zero? (.variadicBufferCountsLength batch)))
              :unsupported-arrow-batch)
    (let [root (.nodes batch 0)
          buffers (buffers! batch body 9)
          [^ByteBuffer tags ^ByteBuffer indexes] buffers]
      (require! (and (= n (.length root)) (= -1 (.nullCount root))) :unsupported-arrow-nodes)
      (require! (and (= n (.limit tags)) (= (* 4 n) (.limit indexes))) :unsupported-arrow-buffer-layout)
      (require! (every? #(and (zero? (.get tags %)) (= % (.getInt indexes (* 4 %)))) (range n))
                :unsupported-arrow-union-selection)
      (sql-batch-leg! batch buffers 1 2 n nullable?))))

(defn decode-operations
  "Decode one selected SQL-only stream into ordered SQL groups. Nested
   argument IPC remains opaque. No Arrow metadata verification proof,
   mixed operation kinds, SQL semantics or provider refinement claim."
  [bytes]
  (if-not (and (bytes? bytes) (<= 1 (alength ^bytes bytes) max-bytes))
    (assoc base :status :unsupported :reason :arrow-byte-limit)
    (try
      (let [stream (doto (ByteBuffer/wrap ^bytes bytes) (.order ByteOrder/LITTLE_ENDIAN))
            [sm sb] (message! stream MessageHeader/Schema)
            nullable? (schema! sm sb)
            [bm bb] (message! stream MessageHeader/RecordBatch)
            groups (batch! bm bb nullable?)]
        ;; XTDB's installed writer uses a four-byte zero terminator.
        (require! (and (= 4 (.remaining stream)) (zero? (.getInt stream))) :unsupported-arrow-terminator)
        (assoc base :status :decoded :groups groups))
      (catch clojure.lang.ExceptionInfo e (assoc base :status :unsupported :reason (:reason (ex-data e))))
      (catch CharacterCodingException _ (assoc base :status :unsupported :reason :invalid-arrow-utf8))
      (catch Exception _ (assoc base :status :unsupported :reason :invalid-arrow-stream)))))

(def parameterless-profile :xtdb-2.2.0-beta1/selected-parameterless-arrow-operations-v1)
(def ^:private parameterless-base (assoc base :profile parameterless-profile))

(defn- parameterless-rows! [bytes]
  ;; An absent slot represents one invocation. An explicit zero-column
  ;; relation carries its own count, including coalesced invocations.
  (if (nil? bytes)
    1
    (do
      (require! (and (bytes? bytes) (<= 1 (alength ^bytes bytes) max-bytes))
                :arrow-argument-byte-limit)
      (let [stream (doto (ByteBuffer/wrap ^bytes bytes) (.order ByteOrder/LITTLE_ENDIAN))
            [^Message sm ^ByteBuffer sb] (message! stream MessageHeader/Schema)
            ^Schema schema (.header sm (Schema.))]
        (require! (and schema (zero? (.remaining sb))
                       (= Endianness/Little (.endianness schema))
                       (zero? (.fieldsLength schema)) (zero? (.featuresLength schema))
                       (zero? (.customMetadataLength schema)))
                  :unsupported-parameterless-schema)
        (let [[^Message bm ^ByteBuffer bb] (message! stream MessageHeader/RecordBatch)
              ^RecordBatch batch (.header bm (RecordBatch.))]
          (require! (and batch (zero? (.remaining bb))
                         (zero? (.nodesLength batch)) (zero? (.buffersLength batch))
                         (nil? (.compression batch)) (zero? (.variadicBufferCountsLength batch)))
                    :unsupported-parameterless-batch)
          (let [n (.length batch)]
            (require! (<= 1 n max-rows) :arrow-argument-row-limit)
            (require! (and (= 4 (.remaining stream)) (zero? (.getInt stream)))
                      :unsupported-arrow-terminator)
            n))))))

(defn decode-parameterless-arguments
  "Decode an absent argument slot or one selected zero-column Arrow relation.
   Return the exact invocation count. This does not check SQL arity."
  [bytes]
  (try
    (assoc parameterless-base :status :decoded
           :encoding (if (nil? bytes) :absent :zero-column-relation)
           :row-count (parameterless-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc parameterless-base :status :unsupported :reason (:reason (ex-data e))))
    (catch Exception _
      (assoc parameterless-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-parameterless-operations
  "Expand selected SQL groups into ordered invocations with empty argument
   vectors. Reject the entire stream if any group is unsupported or total
   expanded rows exceed the bound. SQL arity, nonempty parameter relations,
   execution semantics and provider refinement remain open."
  [bytes]
  (let [decoded (decode-operations bytes)]
    (if-not (= :decoded (:status decoded))
      (assoc parameterless-base :status :unsupported :reason (:reason decoded))
      (try
        (let [groups (:groups decoded)
              spans (mapv #(parameterless-rows! (:argument-bytes %)) groups)]
          (require! (<= (reduce + 0 spans) max-rows) :arrow-expanded-row-limit)
          (assoc parameterless-base :status :decoded :logged-operation-spans spans
                 :operations (into [] cat
                                   (map (fn [{:keys [query]} n]
                                          (repeat n {:kind :sql :query query :args []}))
                                        groups spans))))
        (catch clojure.lang.ExceptionInfo e
          (assoc parameterless-base :status :unsupported :reason (:reason (ex-data e))))
        (catch Exception _
          (assoc parameterless-base :status :unsupported :reason :invalid-arrow-stream))))))

(def integer-profile :xtdb-2.2.0-beta1/selected-int64-arrow-operations-v1)
(def ^:private integer-base (assoc base :profile integer-profile))
(def ^:private max-argument-columns 64)
(def max-bounded-argument-columns 1024)

(defn- argument-kind! [^Field field name allowed]
  (let [nullable-columns? (contains? allowed :nullable-sql-columns)
        int32? (contains? allowed :sql-int32)
        allowed (disj allowed :nullable-sql-columns :sql-int32)]
    (if (and int32? (= Type/Int (.typeType field))
             (= 32 (.bitWidth ^Int (.type field (Int.))))
             (not (.nullable field)))
      (do (field! field name Type/Int false 0)
          (require! (.isSigned ^Int (.type field (Int.))) :unsupported-integer-type)
          :integer32)
      (if (and nullable-columns? (.nullable field))
        (if (= Type/Null (.typeType field))
          (do (field! field name Type/Null true 0) :null-only-field)
          [:nullable (scalar-kind! field name (conj allowed :nullable-field :nullable-list-fields))])
        (scalar-kind! field name allowed)))))

(defn- argument-column-order! [^Schema schema columns]
  ;; Nodes and buffers follow physical schema order, not SQL positions.
  ;; Admit only an exact permutation of the canonical positional names.
  (let [names (mapv (fn [i] (.name ^Field (.fields schema i))) (range columns))
        expected (mapv #(str "?_" %) (range columns))]
    (require! (= (set names) (set expected)) :unsupported-arrow-argument-column-names)
    (let [physical-index (zipmap names (range columns))]
      (mapv physical-index expected))))

(defn- scalar-rows! [bytes allowed]
  (if (nil? bytes)
    [[]]
    (do
      (require! (and (bytes? bytes) (<= 1 (alength ^bytes bytes) max-bytes))
                :arrow-argument-byte-limit)
      (let [stream (doto (ByteBuffer/wrap ^bytes bytes) (.order ByteOrder/LITTLE_ENDIAN))
            [^Message sm ^ByteBuffer sb] (message! stream MessageHeader/Schema)
            ^Schema schema (.header sm (Schema.))
            columns (.fieldsLength schema)]
        (require! (and (zero? (.remaining sb)) (= Endianness/Little (.endianness schema))
                       (zero? (.featuresLength schema)) (zero? (.customMetadataLength schema))
                       (<= 0 columns (if (contains? allowed :wide-sql-columns)
                                      max-bounded-argument-columns max-argument-columns)))
                  :unsupported-integer-schema)
        (let [reordered? (contains? allowed :reordered-sql-columns)
              order (if reordered? (argument-column-order! schema columns) (vec (range columns)))
              allowed (disj allowed :reordered-sql-columns :wide-sql-columns)
              kinds (mapv (fn [i]
                            (let [^Field field (.fields schema i)]
                              (argument-kind! field (if reordered? (.name field) (str "?_" i)) allowed)))
                          (range columns))
              starts (vec (reductions + 0 (map buffer-count kinds)))
              node-starts (vec (reductions + 0 (map node-count kinds)))]
          (let [[^Message bm ^ByteBuffer bb] (message! stream MessageHeader/RecordBatch)
                ^RecordBatch batch (.header bm (RecordBatch.))
                n (.length batch)]
            (require! (<= 1 n max-rows) :arrow-argument-row-limit)
            (require! (and (= (peek node-starts) (.nodesLength batch)) (nil? (.compression batch))
                           (zero? (.variadicBufferCountsLength batch))) :unsupported-integer-batch)
            (let [buffers (buffers! batch bb (peek starts))
                  readers
                  (mapv (fn [i]
                          ((if (contains? allowed :nullable-sql-columns) sql-argument-reader! value-reader!)
                           (nth kinds i) batch (nth node-starts i) buffers (nth starts i) n))
                        (range columns))]
              (require! (and (= 4 (.remaining stream)) (zero? (.getInt stream)))
                        :unsupported-arrow-terminator)
              (let [positional-readers (mapv readers order)]
                (mapv (fn [row] (mapv #(% row) positional-readers)) (range n))))))))))

(defn- fixed-rows! [bytes allow-boolean?]
  (scalar-rows! bytes (if allow-boolean? #{:integer :boolean} #{:integer})))

(defn- integer-rows! [bytes] (fixed-rows! bytes false))

(defn decode-integer-arguments
  "Decode selected nonnullable signed int64 columns in positional order,
   or a parameterless relation. No numeric coercion or SQL arity claim."
  [bytes]
  (try
    (assoc integer-base :status :decoded :rows (integer-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc integer-base :status :unsupported :reason (:reason (ex-data e))))
    (catch Exception _ (assoc integer-base :status :unsupported :reason :invalid-arrow-stream))))

(defn- expand-fixed-operations [bytes result-base rows!]
  (let [decoded (decode-operations bytes)]
    (if-not (= :decoded (:status decoded))
      (assoc result-base :status :unsupported :reason (:reason decoded))
      (try
        (let [{:keys [operations spans]}
              (reduce (fn [{:keys [operations spans]} {:keys [query argument-bytes]}]
                        (let [rows (rows! argument-bytes)]
                          (require! (<= (+ (count operations) (count rows)) max-rows)
                                    :arrow-expanded-row-limit)
                          {:operations (into operations (map #(hash-map :kind :sql :query query :args %) rows))
                           :spans (conj spans (count rows))}))
                      {:operations [] :spans []} (:groups decoded))]
          (assoc result-base :status :decoded :operations operations :logged-operation-spans spans))
        (catch clojure.lang.ExceptionInfo e
          (assoc result-base :status :unsupported :reason (:reason (ex-data e))))
        (catch CharacterCodingException _
          (assoc result-base :status :unsupported :reason :invalid-arrow-utf8))
        (catch Exception _ (assoc result-base :status :unsupported :reason :invalid-arrow-stream))))))

(defn decode-integer-operations
  "Expand selected SQL groups with int64 or empty argument rows. Fail
   closed on unsupported types, layouts or excess total invocations."
  [bytes]
  (expand-fixed-operations bytes integer-base integer-rows!))

(def boolean-profile :xtdb-2.2.0-beta1/selected-int64-boolean-arrow-operations-v1)
(def ^:private boolean-base (assoc base :profile boolean-profile))

(defn decode-boolean-arguments
  "Decode selected nonnullable int64 and bit-packed Boolean positional
   columns, including mixed columns and zero-column relations."
  [bytes]
  (try
    (assoc boolean-base :status :decoded :rows (fixed-rows! bytes true))
    (catch clojure.lang.ExceptionInfo e
      (assoc boolean-base :status :unsupported :reason (:reason (ex-data e))))
    (catch Exception _ (assoc boolean-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-boolean-operations
  "Expand selected SQL groups with Boolean, int64 or empty argument rows.
   No nullable columns, SQL arity or execution semantics claim."
  [bytes]
  (expand-fixed-operations bytes boolean-base #(fixed-rows! % true)))

(def string-profile :xtdb-2.2.0-beta1/selected-int64-boolean-utf8-arrow-operations-v1)
(def ^:private string-base (assoc base :profile string-profile))

(defn- string-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string}))

(defn decode-string-arguments
  "Decode selected nonnullable UTF-8, int64 and Boolean positional columns.
   Validate exact offsets and decode each UTF-8 value strictly."
  [bytes]
  (try
    (assoc string-base :status :decoded :rows (string-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc string-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc string-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc string-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-string-operations
  "Expand selected SQL groups with UTF-8, Boolean, int64 or empty rows.
   No nullable columns, coercion, SQL arity or execution semantics claim."
  [bytes]
  (expand-fixed-operations bytes string-base string-rows!))

(def keyword-profile :xtdb-2.2.0-beta1/selected-int64-boolean-utf8-keyword-arrow-operations-v1)
(def ^:private keyword-base (assoc base :profile keyword-profile))

(defn- keyword-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword}))

(defn decode-keyword-arguments
  "Decode selected keyword extension columns and earlier scalar types.
   Require exact extension metadata and the restricted keyword grammar."
  [bytes]
  (try
    (assoc keyword-base :status :decoded :rows (keyword-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc keyword-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc keyword-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc keyword-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-keyword-operations
  "Expand selected SQL groups with keyword, UTF-8, Boolean, int64 or empty
   rows. Other extensions, nullable columns and SQL semantics are excluded."
  [bytes]
  (expand-fixed-operations bytes keyword-base keyword-rows!))

(def uuid-profile :xtdb-2.2.0-beta1/selected-int64-boolean-utf8-keyword-uuid-arrow-operations-v1)
(def ^:private uuid-base (assoc base :profile uuid-profile))

(defn- uuid-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid}))

(defn decode-uuid-arguments
  "Decode selected UUID extension columns and earlier scalar types.
   Require exact extension metadata, fixed width and big-endian UUID bytes."
  [bytes]
  (try
    (assoc uuid-base :status :decoded :rows (uuid-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc uuid-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc uuid-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc uuid-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-uuid-operations
  "Expand selected SQL groups including UUIDs and earlier scalar rows.
   Other extensions, nullable columns and SQL semantics are excluded."
  [bytes]
  (expand-fixed-operations bytes uuid-base uuid-rows!))

(def timestamp-profile :xtdb-2.2.0-beta1/selected-z-micros-scalar-arrow-operations-v1)
(def ^:private timestamp-base (assoc base :profile timestamp-profile))

(defn- timestamp-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp}))

(defn decode-timestamp-arguments
  "Decode selected nonnullable Z-zone epoch-microsecond timestamp columns
   and earlier scalar values. Preserve the provider's ZonedDateTime value;
   reject other timezone labels, units and out-of-domain instants."
  [bytes]
  (try
    (assoc timestamp-base :status :decoded :rows (timestamp-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc timestamp-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc timestamp-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc timestamp-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-timestamp-operations
  "Expand selected SQL groups with Z-zone timestamps and earlier scalars.
   No SQL temporal semantics, coercion or general timezone support."
  [bytes]
  (expand-fixed-operations bytes timestamp-base timestamp-rows!))

(def utc-timestamp-profile :xtdb-2.2.0-beta1/selected-z-utc-micros-scalar-arrow-operations-v1)
(def ^:private utc-timestamp-base (assoc base :profile utc-timestamp-profile))

(defn- utc-timestamp-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc}))

(defn decode-utc-timestamp-arguments
  "Decode selected nonnullable epoch-microsecond columns with Z or UTC
   timezone labels. Preserve exact zone identity, not merely the offset."
  [bytes]
  (try
    (assoc utc-timestamp-base :status :decoded :rows (utc-timestamp-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc utc-timestamp-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc utc-timestamp-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc utc-timestamp-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-utc-timestamp-operations
  "Expand selected SQL groups with Z and UTC timestamps and earlier scalars.
   No other timezone, SQL temporal semantics or document decoding claim."
  [bytes]
  (expand-fixed-operations bytes utc-timestamp-base utc-timestamp-rows!))

(def int64-list-profile :xtdb-2.2.0-beta1/selected-int64-list-scalar-arrow-operations-v1)
(def ^:private int64-list-base (assoc base :profile int64-list-profile))

(defn- int64-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :int64-list}))

(defn decode-int64-list-arguments
  "Decode selected nonnullable homogeneous int64 vectors and earlier scalars.
   Bound each vector to 256 elements. Other child schemas remain excluded."
  [bytes]
  (try
    (assoc int64-list-base :status :decoded :rows (int64-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc int64-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc int64-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc int64-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-int64-list-operations
  "Expand selected SQL groups containing homogeneous int64 vectors and
   earlier scalar values. No heterogeneous, nested or nullable lists."
  [bytes]
  (expand-fixed-operations bytes int64-list-base int64-list-rows!))

(def scalar-list-profile :xtdb-2.2.0-beta1/selected-homogeneous-scalar-list-arrow-operations-v1)
(def ^:private scalar-list-base (assoc base :profile scalar-list-profile))

(defn- scalar-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :scalar-list}))

(defn decode-scalar-list-arguments
  "Decode bounded homogeneous nonnullable int64, Boolean, UTF-8, keyword
   and UUID vectors alongside earlier scalar columns. No recursive lists."
  [bytes]
  (try
    (assoc scalar-list-base :status :decoded :rows (scalar-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc scalar-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc scalar-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc scalar-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-scalar-list-operations
  "Expand selected SQL groups with homogeneous non-temporal scalar vectors
   and earlier scalar values. No heterogeneous or nullable list children."
  [bytes]
  (expand-fixed-operations bytes scalar-list-base scalar-list-rows!))

(def temporal-list-profile :xtdb-2.2.0-beta1/selected-homogeneous-temporal-scalar-list-arrow-operations-v1)
(def ^:private temporal-list-base (assoc base :profile temporal-list-profile))

(defn- temporal-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :temporal-list}))

(defn decode-temporal-list-arguments
  "Decode bounded homogeneous nonnullable scalar vectors including Z and UTC
   microsecond timestamps. Preserve exact child timezone labels and bounds."
  [bytes]
  (try
    (assoc temporal-list-base :status :decoded :rows (temporal-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc temporal-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc temporal-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc temporal-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-temporal-list-operations
  "Expand selected SQL groups with homogeneous scalar vectors including
   temporal children. No heterogeneous, nested or nullable children."
  [bytes]
  (expand-fixed-operations bytes temporal-list-base temporal-list-rows!))

(def union-list-profile :xtdb-2.2.0-beta1/selected-dense-union-scalar-list-arrow-operations-v1)
(def ^:private union-list-base (assoc base :profile union-list-profile))

(defn- union-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :union-list}))

(defn decode-union-list-arguments
  "Decode homogeneous vectors and selected heterogeneous vectors of int64,
   Boolean, UTF-8, keyword and UUID values. Require dense canonical child
   selections; no null, temporal union leg or recursive child support."
  [bytes]
  (try
    (assoc union-list-base :status :decoded :rows (union-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc union-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc union-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc union-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-union-list-operations
  "Expand selected SQL groups including bounded dense-union scalar lists."
  [bytes]
  (expand-fixed-operations bytes union-list-base union-list-rows!))

(def temporal-union-list-profile :xtdb-2.2.0-beta1/selected-temporal-dense-union-scalar-list-arrow-operations-v1)
(def ^:private temporal-union-list-base (assoc base :profile temporal-union-list-profile))

(defn- temporal-union-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :temporal-union-list}))

(defn decode-temporal-union-list-arguments
  "Decode selected heterogeneous scalar lists including the retained UTC
   microsecond timestamp leg. Decode retained zone identity, not submitted
   zone identity. Homogeneous Z and UTC lists remain supported."
  [bytes]
  (try
    (assoc temporal-union-list-base :status :decoded :rows (temporal-union-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc temporal-union-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc temporal-union-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc temporal-union-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-temporal-union-list-operations
  "Expand selected SQL groups including heterogeneous scalar and UTC timestamp lists."
  [bytes]
  (expand-fixed-operations bytes temporal-union-list-base temporal-union-list-rows!))

(def empty-list-profile :xtdb-2.2.0-beta1/selected-empty-and-scalar-list-arrow-operations-v1)
(def ^:private empty-list-base (assoc base :profile empty-list-profile))

(defn- empty-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :empty-list}))

(defn decode-empty-list-arguments
  "Decode selected scalar lists, including all-empty vectors with a zero-length
   Null child. Null-valued elements and top-level null arguments are excluded."
  [bytes]
  (try
    (assoc empty-list-base :status :decoded :rows (empty-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc empty-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc empty-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc empty-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-empty-list-operations
  "Expand selected SQL groups including all-empty and typed scalar vectors."
  [bytes]
  (expand-fixed-operations bytes empty-list-base empty-list-rows!))

(def recursive-list-profile :xtdb-2.2.0-beta1/selected-recursive-list-arrow-operations-v1)
(def ^:private recursive-list-base (assoc base :profile recursive-list-profile))

(defn- recursive-list-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc :empty-list :recursive-list}))

(defn decode-recursive-list-arguments
  "Decode selected homogeneous nesting of vectors up to eight list levels,
   with existing scalar, scalar-union or empty terminal children. This is
   physical diagnostic decoding, not admission to the reference domain."
  [bytes]
  (try
    (assoc recursive-list-base :status :decoded :rows (recursive-list-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc recursive-list-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc recursive-list-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc recursive-list-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-recursive-list-operations
  "Expand selected SQL groups including bounded homogeneous nesting of lists.
   No union leg containing a list or map, or reference document admission."
  [bytes]
  (expand-fixed-operations bytes recursive-list-base recursive-list-rows!))

(def struct-map-profile :xtdb-2.2.0-beta1/selected-struct-map-arrow-operations-v1)
(def ^:private struct-map-base (assoc base :profile struct-map-profile))

(defn- struct-map-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map}))

(defn decode-struct-map-arguments
  "Decode selected nonnullable nonempty structs with distinct simple lowercase
   field names and recursively qualified children. Diagnostic only; does not
   admit map-valued SQL parameters to the reference or provider semantics."
  [bytes]
  (try
    (assoc struct-map-base :status :decoded :rows (struct-map-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc struct-map-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc struct-map-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc struct-map-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-struct-map-operations
  "Expand selected SQL groups including diagnostic struct-map values."
  [bytes]
  (expand-fixed-operations bytes struct-map-base struct-map-rows!))

(def document-key-profile :xtdb-2.2.0-beta1/selected-document-key-arrow-operations-v1)
(def ^:private document-key-base (assoc base :profile document-key-profile))

(defn- document-key-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map :document-keys}))

(defn decode-document-key-arguments
  "Decode selected structs with canonical reference document keys, including
   the outer _id spelling. Interpret retained field names, not original
   caller aliases. No document identity, admission or execution claim."
  [bytes]
  (try
    (assoc document-key-base :status :decoded :rows (document-key-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc document-key-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc document-key-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc document-key-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-document-key-operations
  "Expand selected SQL groups with diagnostic canonical document key maps."
  [bytes]
  (expand-fixed-operations bytes document-key-base document-key-rows!))

(def empty-struct-profile :xtdb-2.2.0-beta1/selected-empty-struct-arrow-operations-v1)
(def ^:private empty-struct-base (assoc base :profile empty-struct-profile))

(defn- empty-struct-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map :document-keys :empty-struct}))

(defn decode-empty-struct-arguments
  "Decode selected canonical-key structs including zero-field nonnullable
   maps. Preserve row cardinality; nullable and absent fields are excluded."
  [bytes]
  (try
    (assoc empty-struct-base :status :decoded :rows (empty-struct-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc empty-struct-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc empty-struct-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc empty-struct-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-empty-struct-operations
  "Expand selected diagnostic SQL groups including empty struct maps."
  [bytes]
  (expand-fixed-operations bytes empty-struct-base empty-struct-rows!))

(def nullable-struct-profile :xtdb-2.2.0-beta1/selected-nullable-scalar-struct-arrow-operations-v1)
(def ^:private nullable-struct-base (assoc base :profile nullable-struct-profile))

(defn- nullable-struct-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map :document-keys :empty-struct
                        :nullable-struct-fields}))

(defn decode-nullable-struct-arguments
  "Decode selected nullable scalar struct fields by omitting invalid entries.
   The retained representation cannot distinguish explicit null from absent
   keys. Diagnostic only; nullable IDs, containers and SQL parameters reject."
  [bytes]
  (try
    (assoc nullable-struct-base :status :decoded :rows (nullable-struct-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc nullable-struct-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc nullable-struct-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc nullable-struct-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-nullable-struct-operations
  "Expand selected diagnostic SQL groups with nullable scalar struct fields."
  [bytes]
  (expand-fixed-operations bytes nullable-struct-base nullable-struct-rows!))

(def null-only-struct-profile :xtdb-2.2.0-beta1/selected-null-only-scalar-struct-arrow-operations-v1)
(def ^:private null-only-struct-base (assoc base :profile null-only-struct-profile))

(defn- null-only-struct-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map :document-keys :empty-struct
                        :nullable-struct-fields :null-only-fields}))

(defn decode-null-only-struct-arguments
  "Decode selected nullable scalar and null-only struct fields by omission.
   Null-only fields require exact row and null counts and no child buffers.
   Diagnostic only; original absent-versus-null identity is unavailable."
  [bytes]
  (try
    (assoc null-only-struct-base :status :decoded :rows (null-only-struct-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc null-only-struct-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc null-only-struct-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc null-only-struct-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-null-only-struct-operations
  "Expand selected diagnostic SQL groups with null-only struct fields."
  [bytes]
  (expand-fixed-operations bytes null-only-struct-base null-only-struct-rows!))

(def nullable-list-struct-profile :xtdb-2.2.0-beta1/selected-nullable-list-struct-arrow-operations-v1)
(def ^:private nullable-list-struct-base (assoc base :profile nullable-list-struct-profile))

(defn- nullable-list-struct-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map :document-keys :empty-struct
                        :nullable-struct-fields :null-only-fields :nullable-list-fields}))

(defn decode-nullable-list-struct-arguments
  "Decode selected nullable vector fields by omission, requiring invalid
   entries to cover no child values. Present empty vectors remain present.
   Diagnostic only; nullable struct containers and list elements reject."
  [bytes]
  (try
    (assoc nullable-list-struct-base :status :decoded :rows (nullable-list-struct-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc nullable-list-struct-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc nullable-list-struct-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc nullable-list-struct-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-nullable-list-struct-operations
  "Expand selected diagnostic SQL groups with nullable vector fields."
  [bytes]
  (expand-fixed-operations bytes nullable-list-struct-base nullable-list-struct-rows!))

(def nullable-map-struct-profile :xtdb-2.2.0-beta1/selected-nullable-map-struct-arrow-operations-v1)
(def ^:private nullable-map-struct-base (assoc base :profile nullable-map-struct-profile))

(defn- nullable-map-struct-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :struct-map :document-keys :empty-struct
                        :nullable-struct-fields :null-only-fields :nullable-list-fields :nullable-map-fields}))

(defn decode-nullable-map-struct-arguments
  "Decode selected nullable struct fields by omission, requiring hidden
   child values to be absent or selected zero/false/empty padding.
   Present empty maps remain present. Diagnostic only."
  [bytes]
  (try
    (assoc nullable-map-struct-base :status :decoded :rows (nullable-map-struct-rows! bytes))
    (catch clojure.lang.ExceptionInfo e
      (assoc nullable-map-struct-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _
      (assoc nullable-map-struct-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc nullable-map-struct-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-nullable-map-struct-operations
  "Expand selected diagnostic SQL groups with nullable structured-map fields."
  [bytes]
  (expand-fixed-operations bytes nullable-map-struct-base nullable-map-struct-rows!))

(def put-envelope-profile :xtdb-2.2.0-beta1/selected-single-put-envelope-arrow-v1)
(def ^:private put-envelope-base (assoc base :profile put-envelope-profile))

(defn- decode-put-envelope* [bytes field-options]
  (try
    (assoc put-envelope-base :status :decoded :groups (put/read-envelope! bytes field-options)
           :iid-correspondence :unchecked)
    (catch clojure.lang.ExceptionInfo e (assoc put-envelope-base :status :unsupported :reason (:reason (ex-data e))))
    (catch CharacterCodingException _ (assoc put-envelope-base :status :unsupported :reason :invalid-arrow-utf8))
    (catch Exception _ (assoc put-envelope-base :status :unsupported :reason :invalid-arrow-stream))))

(defn decode-put-envelope
  "Decode a single selected put group and table with absent outer bounds.
   Retain IID bytes without verifying their correspondence to document IDs.
   Nonnullable selected documents only; no execution or admission claim."
  [bytes]
  (decode-put-envelope* bytes #{}))

(defn- verify-put-iids [decoded profile derive-iid]
  (let [result-base (assoc base :profile profile)]
    (if-not (= :decoded (:status decoded))
      (assoc result-base :status :unsupported :reason (:reason decoded))
      (try
        (doseq [{:keys [documents iids]} (:groups decoded)]
          (require! (= (count documents) (count iids)) :document-iid-count-mismatch)
          (doseq [[doc retained] (map vector documents iids)]
            (require! (= retained (derive-iid (:xt/id doc))) :document-iid-mismatch)))
        (assoc decoded :profile profile :iid-correspondence :matched)
        (catch clojure.lang.ExceptionInfo e
          (assoc result-base :status :unsupported :reason (:reason (ex-data e))))))))

(defn- decode-verified-iid-put [bytes profile derive-iid]
  (verify-put-iids (decode-put-envelope bytes) profile derive-iid))

(def integer-iid-put-profile :xtdb-2.2.0-beta1/selected-integer-iid-put-arrow-v1)

(defn decode-integer-iid-put
  "Decode the selected single put envelope and independently verify each
   retained IID against its signed int64 document ID. Other ID families
   reject. This is retained identity correspondence, not execution proof."
  [bytes]
  (decode-verified-iid-put bytes integer-iid-put-profile iid/integer-iid))

(def string-iid-put-profile :xtdb-2.2.0-beta1/selected-string-iid-put-arrow-v1)

(defn decode-string-iid-put
  "Decode the selected single put envelope and independently verify every
   retained IID against its exact string document ID. Other families reject."
  [bytes]
  (decode-verified-iid-put bytes string-iid-put-profile iid/string-iid))

(def keyword-iid-put-profile :xtdb-2.2.0-beta1/selected-keyword-iid-put-arrow-v1)

(defn decode-keyword-iid-put
  "Decode the selected single put envelope and independently verify every
   retained IID against its exact keyword document ID. Other families reject."
  [bytes]
  (decode-verified-iid-put bytes keyword-iid-put-profile iid/keyword-iid))

(def uuid-iid-put-profile :xtdb-2.2.0-beta1/selected-uuid-iid-put-arrow-v1)

(defn decode-uuid-iid-put
  "Decode the selected single put envelope and independently verify every
   retained IID against its exact UUID document ID. Other families reject."
  [bytes]
  (decode-verified-iid-put bytes uuid-iid-put-profile iid/uuid-iid))

(def verified-iid-put-profile :xtdb-2.2.0-beta1/selected-verified-iid-put-arrow-v1)

(defn decode-verified-put
  "Verify selected single-put envelopes across all four identifier families.
   The existing envelope schema still excludes heterogeneous ID columns."
  [bytes]
  (decode-verified-iid-put bytes verified-iid-put-profile iid/document-iid))

(def mixed-id-put-profile :xtdb-2.2.0-beta1/selected-mixed-id-verified-put-arrow-v1)

(defn decode-mixed-id-put
  "Verify selected put envelopes with homogeneous or mixed scalar ID columns.
   Only outer _id fields admit the four-family dense union. This does not
   establish cross-family injectivity, authenticity or transaction admission."
  [bytes]
  (verify-put-iids (decode-put-envelope* bytes #{:mixed-document-ids}) mixed-id-put-profile iid/document-iid))

(def nullable-document-put-profile :xtdb-2.2.0-beta1/selected-nullable-document-verified-put-arrow-v1)

(defn decode-nullable-document-put
  "Verify selected put envelopes including nullable document fields. Omit
   invalid fields according to the retained representation; preserve present
   empty containers and exact ID/IID pairs. No submission identity or admission claim."
  [bytes]
  (verify-put-iids
    (decode-put-envelope* bytes #{:mixed-document-ids :nullable-struct-fields :null-only-fields
                                  :nullable-list-fields :nullable-map-fields})
    nullable-document-put-profile iid/document-iid))

(def temporal-document-put-profile :xtdb-2.2.0-beta1/selected-temporal-document-verified-put-arrow-v1)

(defn decode-temporal-document-put
  "Verify selected retained document puts with explicit UTC microsecond
   valid-time row fields. Preserve bounds in documents, not outer metadata.
   No inference of default bounds, interval validity or execution."
  [bytes]
  (verify-put-iids
    (decode-put-envelope* bytes #{:mixed-document-ids :nullable-struct-fields :null-only-fields
                                  :nullable-list-fields :nullable-map-fields :document-valid-time})
    temporal-document-put-profile iid/document-iid))

(def nullable-temporal-document-put-profile :xtdb-2.2.0-beta1/selected-nullable-temporal-document-verified-put-arrow-v1)

(defn decode-nullable-temporal-document-put
  "Verify selected retained puts with nullable UTC microsecond row bounds.
   Omit invalid bound slots; preserve present bounds and verify every IID.
   No inference of default bounds, interval validity or execution."
  [bytes]
  (verify-put-iids
    (decode-put-envelope* bytes #{:mixed-document-ids :nullable-struct-fields :null-only-fields
                                  :nullable-list-fields :nullable-map-fields :document-valid-time
                                  :nullable-document-valid-time})
    nullable-temporal-document-put-profile iid/document-iid))

(def multi-group-put-profile :xtdb-2.2.0-beta1/selected-multi-group-verified-put-arrow-v1)

(defn decode-multi-group-put
  "Verify ordered retained put groups targeting one table. Bound the group
   count to 256, each group to 256 documents and the total to 4096. Preserve
   physical group boundaries, not original submission or execution identity."
  [bytes]
  (let [r (verify-put-iids
            (decode-put-envelope* bytes #{:mixed-document-ids :nullable-struct-fields :null-only-fields
                                          :nullable-list-fields :nullable-map-fields :document-valid-time
                                          :nullable-document-valid-time :multiple-put-groups})
            multi-group-put-profile iid/document-iid)]
    (if (= :decoded (:status r))
      (assoc r :logged-operation-spans (mapv (constantly 1) (:groups r)))
      r)))

(def multi-table-put-profile :xtdb-2.2.0-beta1/selected-multi-table-verified-put-arrow-v1)

(defn decode-multi-table-put
  "Verify selected ordered put groups targeting up to 16 tables, preserving
   table-local document spans and global IID correspondence."
  [bytes]
  (let [r (verify-put-iids
            (decode-put-envelope* bytes #{:mixed-document-ids :nullable-struct-fields :null-only-fields
                                          :nullable-list-fields :nullable-map-fields :document-valid-time
                                          :nullable-document-valid-time :multiple-put-groups :multiple-put-tables})
            multi-table-put-profile iid/document-iid)]
    (if (= :decoded (:status r))
      (assoc r :logged-operation-spans (mapv (constantly 1) (:groups r)))
      r)))

(def mixed-sql-put-profile :xtdb-2.2.0-beta1/selected-mixed-sql-put-arrow-v1)

(defn- mixed-schema! [^Message m ^ByteBuffer body single-leg?]
  (let [^Schema schema (.header m (Schema.))]
    (require! (and schema (zero? (.remaining body)) (= Endianness/Little (.endianness schema))
                   (= 1 (.fieldsLength schema)) (zero? (.featuresLength schema))
                   (zero? (.customMetadataLength schema))) :unsupported-arrow-schema)
    (let [^Field root (.fields schema 0)
          leg-count (.childrenLength root)
          _ (require! (if single-leg? (<= 1 leg-count 2) (= 2 leg-count)) :unsupported-arrow-field)
          _ (field! root "tx-ops" Type/Union false leg-count)
          ^Union u (.type root (Union.))
          children (mapv #(.children root %) (range leg-count))]
      (require! (and u (= UnionMode/Dense (.mode u)) (zero? (.typeIdsLength u))) :unsupported-arrow-union)
      (let [names (set (map #(.name ^Field %) children))]
        (require! (and (= leg-count (count names))
                       (every? #{"sql" "put-docs"} names)) :unsupported-arrow-field))
      (mapv (fn [^Field child]
              (case (.name child)
                "sql" {:kind :sql :nullable? (sql-schema-leg! child) :nodes 3 :buffers 7}
                "put-docs" (let [legs (put/read-schema-leg! child #{:mixed-document-ids :nullable-struct-fields
                                                                   :null-only-fields :nullable-list-fields
                                                                   :nullable-map-fields :document-valid-time
                                                                   :nullable-document-valid-time :multiple-put-groups
                                                                   :multiple-put-tables})]
                             {:kind :put-docs :legs legs :nodes (put/leg-node-count legs)
                              :buffers (put/leg-buffer-count legs)}))) children))))

(defn- mixed-batch! [^Message m ^ByteBuffer body legs outer-bounds?]
  (let [^RecordBatch batch (.header m (RecordBatch.))
        n (.length batch)
        nodes (vec (reductions + 1 (map :nodes legs)))
        starts (vec (reductions + 2 (map :buffers legs)))]
    (require! (and (<= (count legs) n 256) (= (peek nodes) (.nodesLength batch))
                   (nil? (.compression batch)) (zero? (.variadicBufferCountsLength batch))) :unsupported-arrow-mixed-batch)
    (let [root (.nodes batch 0)
          counts (mapv #(.length (.nodes batch %)) (pop nodes))
          buffers (buffers! batch body (peek starts))
          [^ByteBuffer tags ^ByteBuffer indexes] buffers]
      (require! (and (= n (.length root)) (= -1 (.nullCount root))
                     (every? #(<= 1 % n) counts) (= n (reduce + counts))) :unsupported-arrow-mixed-nodes)
      (require! (and (= n (.limit tags)) (= (* 4 n) (.limit indexes))) :unsupported-arrow-buffer-layout)
      (let [selections (mapv #(vector (int (.get tags %)) (.getInt indexes (* 4 %))) (range n))
            seen (reduce (fn [seen [tag idx]]
                           (require! (and (<= 0 tag (dec (count legs))) (= idx (nth seen tag)) (< idx (nth counts tag)))
                                     :unsupported-arrow-union-selection)
                           (update seen tag inc)) (vec (repeat (count legs) 0)) selections)]
        (require! (= counts seen) :unsupported-arrow-union-selection)
        (let [groups (mapv (fn [{:keys [kind nullable? legs]} node start count]
                             (case kind
                               :sql (sql-batch-leg! batch buffers node start count nullable?)
                               :put-docs (put/read-batch-leg! batch buffers legs node start count true outer-bounds?)))
                           legs (pop nodes) (pop starts) counts)]
          (mapv (fn [[tag idx]] (get-in groups [tag idx])) selections))))))

(defn- decode-mixed-sql-put* [bytes selected-profile rows! & [single-leg?]]
  (let [result-base (assoc base :profile selected-profile)]
    (try
      (require! (and (bytes? bytes) (<= 1 (alength ^bytes bytes) max-bytes)) :arrow-byte-limit)
      (let [stream (doto (ByteBuffer/wrap ^bytes bytes) (.order ByteOrder/LITTLE_ENDIAN))
            [sm sb] (message! stream MessageHeader/Schema)
            legs (mixed-schema! sm sb single-leg?)
            [bm bb] (message! stream MessageHeader/RecordBatch)
            groups (mixed-batch! bm bb legs single-leg?)]
        (require! (and (= 4 (.remaining stream)) (zero? (.getInt stream))) :unsupported-arrow-terminator)
        (let [verified (verify-put-iids (assoc result-base :status :decoded :groups (filterv #(= :put-docs (:kind %)) groups))
                                        selected-profile iid/document-iid)]
          (require! (= :decoded (:status verified)) (:reason verified))
          (let [{:keys [operations spans]}
                (reduce (fn [{:keys [operations spans]} {:keys [kind query argument-bytes] :as group}]
                          (let [rows (case kind
                                       :sql (mapv #(hash-map :kind :sql :query query :args %) (rows! argument-bytes))
                                       :put-docs [group])]
                            (require! (<= (+ (count operations) (count rows)) max-rows) :arrow-expanded-row-limit)
                            {:operations (into operations rows) :spans (conj spans (count rows))}))
                        {:operations [] :spans []} groups)]
            (assoc result-base :status :decoded :operations operations :logged-operation-spans spans
                   :iid-correspondence (if (some #(= :put-docs (:kind %)) legs) :matched :not-applicable)))))
      (catch clojure.lang.ExceptionInfo e (assoc result-base :status :unsupported :reason (:reason (ex-data e))))
      (catch CharacterCodingException _ (assoc result-base :status :unsupported :reason :invalid-arrow-utf8))
      (catch Exception _ (assoc result-base :status :unsupported :reason :invalid-arrow-stream)))))

(defn decode-mixed-sql-put
  "Independently interpret a selected two-leg SQL/put transaction stream.
   Expand empty or signed int64 SQL argument rows, preserve ordered put
   groups, and verify every IID. No execution or SQL arity claim."
  [bytes]
  (decode-mixed-sql-put* bytes mixed-sql-put-profile integer-rows!))

(def mixed-scalar-sql-put-profile :xtdb-2.2.0-beta1/selected-mixed-scalar-sql-put-arrow-v1)

(defn decode-mixed-scalar-sql-put
  "Verify selected mixed SQL/put streams with the previously qualified
   nonnullable int64, Boolean, UTF-8, keyword, UUID, Z and UTC microsecond
   scalar argument columns. Preserve group order and exact value types."
  [bytes]
  (decode-mixed-sql-put* bytes mixed-scalar-sql-put-profile utc-timestamp-rows!))

(def mixed-recursive-list-sql-put-profile :xtdb-2.2.0-beta1/selected-mixed-recursive-list-sql-put-arrow-v1)

(defn decode-mixed-recursive-list-sql-put
  "Verify selected mixed SQL/put streams with previously qualified scalar
   and recursive vector argument columns. Preserve the existing list depth,
   element and type restrictions, operation order, spans and IID checks.
   Diagnostic only; no SQL execution or provider refinement claim."
  [bytes]
  (decode-mixed-sql-put* bytes mixed-recursive-list-sql-put-profile recursive-list-rows!))

(def mixed-nullable-sql-put-profile :xtdb-2.2.0-beta1/selected-mixed-nullable-sql-put-arrow-v1)

(defn- nullable-sql-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :nullable-sql-columns}))

(defn decode-mixed-nullable-sql-put
  "Interpret selected mixed SQL/put streams with nullable top-level scalar
   and recursive vector argument columns. Preserve nil as a positional
   value, including bufferless Null columns. Nullable list children and
   unqualified union legs reject. Diagnostic only; no admission claim."
  [bytes]
  (decode-mixed-sql-put* bytes mixed-nullable-sql-put-profile nullable-sql-rows!))

(def mixed-positional-sql-put-profile :xtdb-2.2.0-beta1/selected-mixed-positional-sql-put-arrow-v1)

(defn- positional-sql-rows! [bytes]
  (scalar-rows! bytes #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                        :empty-list :recursive-list :nullable-sql-columns :reordered-sql-columns}))

(defn decode-mixed-positional-sql-put
  "Interpret selected mixed SQL/put streams whose argument columns form
   an exact permutation of canonical positional names. Read nodes and
   buffers in physical schema order, then return arguments in SQL order.
   Retain nullable and recursive restrictions. Diagnostic only."
  [bytes]
  (decode-mixed-sql-put* bytes mixed-positional-sql-put-profile positional-sql-rows!))

(def mixed-bounded-sql-put-profile :xtdb-2.2.0-beta1/selected-mixed-bounded-sql-put-arrow-v1)

(defn decode-mixed-bounded-sql-put
  "Interpret the positional mixed profile with one shared value-slot
   budget across all document tables and SQL argument relations. Retain
   individual byte, row, depth and element limits. Diagnostic only."
  [bytes]
  (with-value-budget
    #(decode-mixed-sql-put* bytes mixed-bounded-sql-put-profile positional-sql-rows!)))

(def bounded-operation-profile :xtdb-2.2.1/selected-bounded-sql-put-operations-arrow-v5)

(defn decode-bounded-operations
  "Interpret selected SQL-only, put-only or mixed streams with one shared
   recursive value budget. Select the layout from validated union metadata,
   never by retrying a rejected stream under another profile. Also admit
   nonnullable top-level signed int32 SQL arguments (not document fields),
   and up to 1024 argument columns within the same aggregate value budget. SQL-only
   streams have no IID obligation. Diagnostic only; retain mixed limits."
  [bytes]
  (binding [*allow-evidence-guard-profile?* true]
    (with-value-budget
      #(decode-mixed-sql-put* bytes bounded-operation-profile
                             (fn [args] (scalar-rows! args #{:integer :boolean :string :keyword :uuid :timestamp :timestamp-utc
                                                            :empty-list :recursive-list :nullable-sql-columns :reordered-sql-columns :sql-int32 :wide-sql-columns}))
                             true))))
