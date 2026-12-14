(ns ^:no-doc dk.simongray.html-pieces.plain
  "Plain text read the way its writers mean it: the lines of a text as
  paragraphs, runs of lines, lists and rules.

  A line is a vector of Hiccup nodes, and a blank line is an empty one, so
  that text with links and emphasis in it is read like text alone."
  (:require [clojure.string :as str]
            [dk.simongray.html-pieces.tree :as tree]
            [dk.simongray.html-pieces.whitespace :as whitespace]))

(defn text-lines
  "The lines of the plain text `s`, each without the whitespace at its
  ends."
  [s]
  (map #(let [line (whitespace/strip %)]
          (if (= "" line) [] [line]))
       (str/split-lines s)))

(defn- stripped
  "The `line` without the whitespace at its ends, and without empty text."
  [line]
  (let [end (dec (count line))]
    (into []
          (remove #(= "" %))
          (cond-> line
            (string? (first line))
            (update 0 str/replace #"^[\t\n\f\r ]+" "")

            (string? (peek line))
            (update end str/replace #"[\t\n\f\r ]+$" "")))))

(defn node-lines
  "The lines of the parsed `nodes`, which are text and inline elements. A
  line ends at each line feed in the text between the elements."
  [nodes]
  (->> nodes
       (reduce (fn [lines x]
                 (let [end (dec (count lines))]
                   (if (string? x)
                     (let [[text & more] (str/split x #"\n" -1)]
                       (into (update lines end conj text) (map vector) more))
                     (update lines end conj x))))
               [[]])
       (map stripped)))

(defn inline?
  "Whether the parsed `nodes` are text and elements of `tags` alone, at any
  depth."
  [nodes tags]
  (every? #(or (string? %)
               (and (contains? tags (% 0)) (inline? (subvec % 2) tags)))
          nodes))

(defn- text-length
  "How many characters of text the parsed `nodes` hold."
  [nodes]
  (transduce (map #(if (string? %) (count %) (text-length (subvec % 2))))
             +
             nodes))

;; CommonMark 0.31.2, section 4.1: three or more matching characters, each
;; followed by any number of spaces or tabs. CommonMark takes - _ and *.
(defn- rule?
  "Whether the `line` is a rule, by `opts`: nothing but one of their
  :rule-characters, :rule-length times or more, with or without spaces
  between."
  [line {:keys [rule-characters rule-length]}]
  (let [[text & more] line]
    (and (string? text)
         (nil? more)
         (contains? rule-characters (first text))
         (let [marks (remove #{\space \tab} text)]
           (and (apply = marks)
                (<= rule-length (count marks)))))))

(defn- allowed?
  "Whether `opts` allow every one of the `tags`."
  [{:keys [allowed-tags]} & tags]
  (every? #(contains? allowed-tags %) tags))

(defn- rule-block
  "An hr and the lines after it, when `lines` start with a rule that `opts`
  allow."
  [lines opts]
  (when (and (rule? (first lines) opts) (allowed? opts :hr))
    [[:hr {}] (rest lines)]))

;; CommonMark 0.31.2, section 5.2: an ordered list marker is 1-9 digits
;; and a . or a ), and a bullet list marker is a - + or *. Both take
;; whitespace after them, and an item that interrupts a paragraph isn't
;; empty.
(defn- item
  "The list item that the `line` is, by `opts`, or nil: its :line without
  its marker, its :marker, which is its bullet or the delimiter after its
  number, and its :number in an ordered list."
  [line {:keys [ordered-list-delimiters bullet-list-markers]}]
  (when-let [[_ digits mark text] (and (string? (first line))
                                       (re-matches #"([0-9]{1,9})?(.)[\t ]+(.*)"
                                                   (first line)))]
    (when (and (contains? (if digits
                            ordered-list-delimiters
                            bullet-list-markers)
                          (first mark))
               (or (not= "" text) (next line)))
      {:line   (into (if (= "" text) [] [text]) (rest line))
       :marker mark
       :number (some-> digits parse-long)})))

(defn- items
  "The lines that `item-fn` gives at the start of `lines`, and the lines
  after them. It's given a line and how many lines it has given so far,
  and blank lines between two of its lines are left out."
  [item-fn lines]
  (loop [found [] lines lines]
    (let [more (drop-while empty? lines)]
      (if-let [line (some-> (first more) (item-fn (count found)))]
        (recur (conj found line) (rest more))
        [found lines]))))

;; CommonMark lets only a list that starts at 1 interrupt a paragraph,
;; since a line can start with a number by chance, e.g. a date in Danish.
;; Two lines in a row whose numbers follow each other rarely do.
(defn- list-block
  "A list and the lines after it, when `lines` start with one that `opts`
  allow: :list-length lines or more with the same marker, whose numbers go
  up by one from one of :ordered-list-starts."
  [lines {:keys [ordered-list-starts list-length] :as opts}]
  (when-let [{:keys [marker number]} (item (first lines) opts)]
    (when (and (allowed? opts (if number :ol :ul) :li)
               (or (nil? number) (ordered-list-starts number)))
      (let [next-item     (fn [line n]
                            (let [x (item line opts)]
                              (when (and (= marker (:marker x))
                                         (= (some-> number (+ n)) (:number x)))
                                (:line x))))
            [found more] (items next-item lines)]
        (when (<= list-length (count found))
          [(into (cond
                   (nil? number) [:ul {}]
                   (= 1 number)  [:ol {}]
                   :else         [:ol {:start (str number)}])
                 (map #(into [:li {}] %))
                 found)
           more])))))

(def with-breaks-xf
  "A transducer of lines that gives their nodes, with a br between two
  lines."
  (comp (interpose [[:br {}]]) cat))

(defn- paragraph
  "A paragraph of the lines at the start of `lines`, and the lines after
  it. The paragraph ends at a blank line, a rule or a list, and before or
  after a line of the :paragraph-length of `opts` or longer."
  [lines {:keys [paragraph-length] :as opts}]
  (let [long? #(<= paragraph-length (text-length %))]
    (loop [taken [(first lines)] lines (rest lines)]
      (let [line (first lines)]
        (if (or (empty? line)
                (long? (peek taken))
                (long? line)
                (rule-block lines opts)
                (list-block lines opts))
          [(into [:p {}] with-breaks-xf taken) lines]
          (recur (conj taken line) (rest lines)))))))

(defn blocks
  "The `lines` as Hiccup, by `opts`: paragraphs whose lines have a br
  between them, lists and rules."
  [lines opts]
  (lazy-seq
   (when-let [lines (seq (drop-while empty? lines))]
     (let [[block more] (or (rule-block lines opts)
                            (list-block lines opts)
                            (paragraph lines opts))]
       (cons block (blocks more opts))))))

(def flow-tags
  "The elements that can hold an hr, so that a rule can stand in their
  content."
  (-> (apply disj tree/paragraph-scope :p :pre :hr :dt tree/headings)
      (into #{:html :thead :tbody :tfoot :tr})))

(defn- blank?
  "Whether the `nodes` are nothing but whitespace."
  [nodes]
  (every? #(and (string? %) (whitespace/blank? %)) nodes))

(defn- br?
  "Whether the parsed node `x` is a br."
  [x]
  (and (vector? x) (= :br (x 0))))

(defn- runs
  "The `children` of an element in the runs between their rules: a vector
  of nodes for each run, and :rule for each rule, which is text of its own
  between two br elements or the ends that's a rule by `opts`. A run loses
  the line breaks next to a rule."
  [children opts]
  (let [ruling?  #(rule? (stripped %) opts)
        trimmed  #(->> %
                       (drop-while blank?)
                       reverse
                       (drop-while blank?)
                       reverse)
        segments (reduce (fn [segments x]
                           (if (br? x)
                             (conj segments [])
                             (update segments (dec (count segments)) conj x)))
                         [[]]
                         children)]
    (if (some ruling? segments)
      (mapcat (fn [group]
                (if (ruling? (first group))
                  (map (constantly :rule) group)
                  [(into [] with-breaks-xf (trimmed group))]))
              (partition-by ruling? segments))
      [children])))

(declare ruled)

(defn- ruled-element
  "The nodes in the place of the parsed element `x`, by `opts`: a p in
  parts around its rules, an element that an hr can stand in with its
  content ruled, and any other element as it is."
  [[tag attrs :as x] opts]
  (let [children (subvec x 2)]
    (cond
      (contains? (:literal-tags opts) tag)
      [x]

      (= :p tag)
      (let [found (runs children opts)]
        (if (some #{:rule} found)
          (for [run   found
                :when (or (= :rule run) (not (blank? run)))]
            (if (= :rule run)
              [:hr {}]
              (into [:p attrs] run)))
          [x]))

      (contains? flow-tags tag)
      [(into [tag attrs] (ruled children opts))]

      :else
      [x])))

(defn- ruled-nodes
  "The parsed `nodes` with each rule among them as an hr, and the elements
  among them ruled, by `opts`."
  [nodes opts]
  (->> (runs nodes opts)
       (mapcat #(if (= :rule %) [[:hr {}]] %))
       (mapcat #(if (string? %) [%] (ruled-element % opts)))))

;; no text starts with a rule character in most HTML, which stays as it is
(defn ruled
  "The parsed `nodes` with each rule in their text as an hr, by `opts`. A
  rule is the only text of a p, or text of its own between two br
  elements, and never in an element of :literal-tags."
  [nodes {:keys [rule-characters literal-tags] :as opts}]
  (let [rule-text? #(rule? [(whitespace/strip %)] opts)]
    (if (and (seq rule-characters)
             (allowed? opts :hr)
             (some #(tree/some-text? rule-text? % literal-tags) nodes))
      (ruled-nodes nodes opts)
      nodes)))

(defn- pieces
  "The `run` of nodes in the pieces between its breaks: `n` br elements in
  a row or more, with or without whitespace between them, which are left
  out."
  [run n]
  (loop [found [] piece [] held [] brs 0 nodes run]
    (if-let [[x & more] (seq nodes)]
      (cond
        (br? x)                       (recur found piece (conj held x) (inc brs) more)
        (and (pos? brs) (blank? [x])) (recur found piece (conj held x) brs more)
        (<= n brs)                    (recur (conj found piece) [x] [] 0 more)
        :else                         (recur found (-> piece (into held) (conj x)) [] 0 more))
      (conj found (if (<= n brs) piece (into piece held))))))

(defn- text?
  "Whether the `nodes` hold any text but whitespace."
  [nodes]
  (some #(tree/some-text? (complement whitespace/blank?) % nil) nodes))

(defn paragraphs
  "The `run` of bare text as paragraphs: a p for each piece of it between
  `n` br elements in a row or more, without the whitespace at its ends. A
  piece without text stays as it is, e.g. an image alone."
  [run n]
  (mapcat #(if (text? %) [(into [:p {}] (stripped %))] %)
          (pieces run n)))

;; most HTML has its text in blocks, and stays as it is
(defn with-bare-text
  "The parsed `nodes` with what the :bare-text-fn of `opts` gives in the
  place of each run of bare text among them: Hiccup, read by their
  :shorthand?. A run is text, br elements and elements of their
  :inline-tags that hold nothing else. The function is given each run
  that holds text, as a vector of nodes."
  [nodes {:keys [bare-text-fn inline-tags shorthand?]}]
  (let [tags     (conj inline-tags :br)
        bare?    #(inline? [%] tags)
        replaced (fn [run]
                   (if (and (bare? (first run)) (text? run))
                     (mapcat #(tree/canonical % shorthand?)
                             (tree/nodes (bare-text-fn run)))
                     run))]
    (if (some #(and (bare? %) (text? [%])) nodes)
      (into [] (comp (partition-by bare?) (mapcat replaced)) nodes)
      nodes)))
