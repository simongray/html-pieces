(ns ^:no-doc dk.simongray.html-pieces.autolink
  "The bare web and email addresses of a text as links, by the extended
  autolinks of GitHub Flavored Markdown 0.29, section 6.9."
  (:require [clojure.string :as str]
            [dk.simongray.html-pieces.tokenizer :as tokenizer]
            [dk.simongray.html-pieces.tree :as tree]
            [dk.simongray.whatwg-url :as whatwg-url]))

;; An address is found from the ://, the www. or the @ in it, which few
;; texts hold, since a pattern for all of it would try every word.

(defn- letter?
  "Whether the code `c` is an ASCII letter."
  [^long c]
  (or (<= 0x41 c 0x5A) (<= 0x61 c 0x7A)))

(defn- digit?
  "Whether the code `c` is an ASCII digit."
  [^long c]
  (<= 0x30 c 0x39))

(defn- local?
  "Whether the code `c` can be in an email address before its @: a letter,
  a digit, or one of . _ + and -."
  [^long c]
  (or (letter? c) (digit? c) (== 0x2E c) (== 0x5F c) (== 0x2B c) (== 0x2D c)))

;; GFM: an address ends at whitespace or a <. The whitespace is that of
;; ASCII and of Unicode, by its codes, since \s differs between the JVM
;; and JavaScript.
(def ends
  "The code of each character that an address ends before."
  (into #{0x09 0x0A 0x0C 0x0D 0x20 0x3C 0xA0 0x1680 0x2028 0x2029 0x202F
          0x205F 0x3000}
        (range 0x2000 0x200C)))

(defn- run-start
  "The index in the text `s` where the run of characters that ends before
  `i` starts, when `pred` is true for the code of each."
  [s i pred]
  (loop [j i]
    (if (and (pos? j) (pred (tokenizer/code-at s (dec j))))
      (recur (dec j))
      j)))

(defn- address-end
  "The index in the text `s` where an address that goes on at `i` ends."
  [s i]
  (let [n (count s)]
    (loop [j i]
      (if (and (< j n) (not (contains? ends (tokenizer/code-at s j))))
        (recur (inc j))
        j))))

(defn- indexes
  "Each index of the text `x` in the text `s`."
  [s x]
  (take-while some? (iterate #(str/index-of s x (inc %)) (str/index-of s x))))

;; GFM has an address start after whitespace or one of * _ ~ (, which are
;; Markdown's marks. Here it starts anywhere but after an ASCII letter or
;; digit, since text in e.g. Japanese has no spaces. cmark-gfm does the
;; same for a URL.
(defn- url-spans
  "The start and the end of each run of the text `s` that has a scheme of
  letters, a :// and what follows."
  [s]
  (for [i     (indexes s "://")
        :let  [start (run-start s i letter?)]
        :when (and (< start i)
                   (not (and (pos? start)
                             (digit? (tokenizer/code-at s (dec start))))))]
    [start (address-end s (+ 3 i))]))

(defn- www-spans
  "The start and the end of each run of the text `s` that starts with www.
  in any case."
  [s]
  (for [i     (indexes (tokenizer/lower-ascii s) "www.")
        :when (not (and (pos? i)
                        (let [c (tokenizer/code-at s (dec i))]
                          (or (letter? c) (digit? c)))))]
    [i (address-end s (+ 4 i))]))

(defn- email-spans
  "The start and the end of each run of the text `s` that has the shape of
  an email address."
  [s]
  (for [i     (indexes s "@")
        :let  [start  (run-start s i local?)
               domain (re-find #"^[A-Za-z0-9_-]+(?:\.[A-Za-z0-9_-]+)+"
                               (subs s (inc i)))]
        :when (and (< start i) domain)]
    [start (+ 1 i (count domain))]))

(defn- spans
  "The start and the end of each run of the text `s` that may be an
  address, in order. A run that starts inside another is left out."
  [s]
  (reduce (fn [found [start :as span]]
            (if (some-> (peek found) second (> start))
              found
              (conj found span)))
          []
          (sort-by first (concat (url-spans s) (www-spans s) (email-spans s)))))

(defn- trimmed
  "The address `s` without what GFM leaves out at its end: the `trailing`
  punctuation, a closing parenthesis that has no opening one, and a
  character reference."
  [s trailing]
  (let [n     (count s)
        c     (when (pos? n) (nth s (dec n)))
        times (fn [x] (count (filter #{x} s)))]
    (cond
      (nil? c)
      s

      (or (contains? trailing c)
          (and (= \) c) (< (times \() (times \)))))
      (recur (subs s 0 (dec n)) trailing)

      (= \; c)
      (if-let [reference (re-find #"&[A-Za-z0-9]+;$" s)]
        (recur (subs s 0 (- n (count reference))) trailing)
        s)

      :else
      s)))

;; GFM: a valid domain has at least one period, and no underscore in its
;; last two segments. The URL Standard decides the rest.
(defn- web-href
  "The URL `s` when it parses and its host is a domain of `n` labels or
  more."
  [s n]
  (when-let [host (some-> (whatwg-url/parse s) whatwg-url/hostname)]
    (let [labels (str/split host #"\.")]
      (when (and (<= n (count labels))
                 (not-any? #(str/includes? % "_") (take-last 2 labels)))
        s))))

(defn- link
  "The a element of the address `s`, or nil when it isn't one that `opts`
  make a link of. The text of the link is the address without what trails
  it."
  [s {:keys [autolinks autolink-schemes autolink-trailing www-scheme
             allowed-schemes]}]
  (let [scheme  (some-> (re-find #"^([A-Za-z]+)://" s)
                        second
                        tokenizer/lower-ascii)
        www?    (re-find #"^[Ww][Ww][Ww]\." s)
        address (if (or scheme www?) (trimmed s autolink-trailing) s)
        href    (cond
                  scheme
                  (when (and (contains? autolinks :url)
                             (contains? autolink-schemes scheme)
                             (contains? allowed-schemes scheme))
                    (web-href address 2))

                  ;; the domain is what follows the www.
                  www?
                  (when (and (contains? autolinks :www)
                             (contains? allowed-schemes www-scheme))
                    (web-href (str www-scheme "://" address) 3))

                  ;; an email address doesn't end in a - or a _
                  :else
                  (when (and (contains? autolinks :email)
                             (contains? allowed-schemes "mailto")
                             (not (re-find #"[-_]$" address)))
                    (str "mailto:" address)))]
    (when href
      [:a {:href href} address])))

(defn linked-text
  "The text `s` as nodes: its text, with each bare address that `opts`
  allow as an a element."
  [s opts]
  (let [[nodes at] (reduce (fn [[nodes at :as found] [start end]]
                             (if-let [a (link (subs s start end) opts)]
                               [(cond-> nodes
                                  (< at start) (conj (subs s at start))
                                  :always      (conj a))
                                (+ start (count (peek a)))]
                               found))
                           [[] 0]
                           (spans s))]
    (cond-> nodes
      (< at (count s)) (conj (subs s at)))))

(defn address
  "The href of the text `s` when all of it is one bare address that `opts`
  allow, or nil."
  [s opts]
  (let [[a & more] (linked-text s opts)]
    (when (and (vector? a) (nil? more))
      (:href (a 1)))))

;; most text holds no address, and then no pattern is run on it
(defn address?
  "Whether the text `s` may hold an address."
  [s]
  (or (str/includes? s "://")
      (str/includes? s "@")
      (str/includes? s "ww.")
      (str/includes? s "WW.")
      (str/includes? s "Ww.")
      (str/includes? s "wW.")))

;; most HTML has its addresses in its links alone, and stays as it is
(defn linked
  "The parsed `nodes` with the bare addresses in their text as links, by
  `opts`, but for the text in an element of their :literal-tags."
  [nodes {:keys [autolinks allowed-tags literal-tags] :as opts}]
  (if (and (seq autolinks)
           (contains? allowed-tags :a)
           (some #(tree/some-text? address? % literal-tags) nodes))
    (letfn [(node [x]
              (cond
                (string? x)
                (if (address? x) (linked-text x opts) [x])

                ;; an element without an address stays the one it is
                (tree/some-text? address? x literal-tags)
                [(into [(x 0) (x 1)] (mapcat node) (subvec x 2))]

                :else
                [x]))]
      (into [] (mapcat node) nodes))
    nodes))
