(ns dk.simongray.html-pieces.plain-test
  "Plain text read by its lines, and the rules and bare addresses of HTML."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [dk.simongray.html-pieces :as html]))

(def long-line
  "A line of prose, longer than paragraph-length."
  (str/join " " (repeat 20 "prose")))

(deftest paragraphs-and-runs-of-lines
  (testing "a blank line starts a paragraph, and short lines keep their breaks"
    (is (= [[:p {} "Host: Ann" [:br {}] "Guest: Bo"] [:p {} "Thanks"]]
           (html/hiccup "Host: Ann\n  Guest: Bo \n\n \nThanks\n"))))
  (testing "the break beside a long line starts a paragraph"
    (is (= [[:p {} long-line] [:p {} long-line] [:p {} "Host: Ann" [:br {}] "Guest: Bo"]]
           (html/hiccup (str long-line "\n" long-line "\nHost: Ann\nGuest: Bo"))))
    (is (= [[:p {} "Short"] [:p {} long-line] [:p {} "Short"]]
           (html/hiccup (str "Short\n" long-line "\nShort")))
        "before it and after it"))
  (testing "by the :paragraph-length"
    (is (= [[:p {} "one"] [:p {} "two"]]
           (html/hiccup "one\ntwo" {:paragraph-length 0}))
        "every line, with 0")
    (is (= [[:p {} long-line [:br {}] "two"]]
           (html/hiccup (str long-line "\ntwo") {:paragraph-length ##Inf}))
        "and none, with ##Inf"))
  (testing "as text and as Markdown"
    (is (= (str long-line "\n\nHost: Ann\nGuest: Bo")
           (html/text (str long-line "\nHost: Ann\nGuest: Bo"))))
    (is (= (str long-line "\n\nHost: Ann\\\nGuest: Bo")
           (html/markdown (str long-line "\nHost: Ann\nGuest: Bo"))))))

(deftest lists-in-plain-text
  (testing "numbered lines in a row, from 1 without a gap"
    (is (= [[:p {} "Dilemmas:"] [:ol {} [:li {} "Alice"] [:li {} "Bo & Co"] [:li {} "Cy"]] [:p {} "Bye"]]
           (html/hiccup "Dilemmas:\n1. Alice\n2. Bo &amp; Co\n3. Cy\nBye")))
    (is (= [[:ol {} [:li {} "one"] [:li {} "two"]]]
           (html/hiccup "1) one\n\n2)\ttwo"))
        "with a bracket, and a blank line between the items")
    (is (= [[:ol {:start "0"} [:li {} "Intro"] [:li {} "Song"]]]
           (html/hiccup "00. Intro\n01. Song"))
        "from 0, and with leading zeros")
    (is (= "<ol start=\"0\"><li>Intro</li><li>Song</li></ol>"
           (html/sanitize "00. Intro\n01. Song"))))
  (testing "numbered lines that aren't a list"
    (is (= [[:p {} "24. december sender vi igen."]]
           (html/hiccup "24. december sender vi igen."))
        "a date")
    (is (= [[:p {} "1. one" [:br {}] "3. three"]]
           (html/hiccup "1. one\n3. three"))
        "a gap")
    (is (= [[:p {} "3. three" [:br {}] "4. four"]]
           (html/hiccup "3. three\n4. four"))
        "another start")
    (is (= [[:p {} "1. one" [:br {}] "2) two"]]
           (html/hiccup "1. one\n2) two"))
        "two delimiters")
    (is (= [[:p {} "1.5 million" [:br {}] "2.5 million"]]
           (html/hiccup "1.5 million\n2.5 million"))
        "no space after the number")
    (is (= [[:p {} "1. one"] [:p {} "Text"]]
           (html/hiccup "1. one\n\nText"))
        "one line alone"))
  (testing "the items after a list ends are text"
    (is (= [[:ol {} [:li {} "one"] [:li {} "two"]] [:p {} "and" [:br {}] "3. three"]]
           (html/hiccup "1. one\n2. two\nand\n3. three"))))
  (testing "bulleted lines in a row, with the same marker"
    (is (= [[:ul {} [:li {} "one"] [:li {} "two"]] [:ul {} [:li {} "three"] [:li {} "four"]]]
           (html/hiccup (str "- one\n- two\n" (char 0x2022) " three\n" (char 0x2022) " four"))))
    (is (= [[:p {} "- Det er vildt, siger hun."]]
           (html/hiccup "- Det er vildt, siger hun."))
        "but not one line alone, e.g. a quote")
    (is (= [[:p {} "-one" [:br {}] "-two"]]
           (html/hiccup "-one\n-two"))
        "nor without a space"))
  (testing "by the options"
    (is (= [[:ol {:start "3"} [:li {} "c"] [:li {} "d"]]]
           (html/hiccup "3. c\n4. d" {:ordered-list-starts nat-int?})))
    (is (= [[:ul {} [:li {} "a"]]]
           (html/hiccup "+ a" {:bullet-list-markers #{\+} :list-length 1})))
    (is (= [[:p {} "1. a" [:br {}] "2. b"] [:p {} "- c" [:br {}] "- d"]]
           (html/hiccup "1. a\n2. b\n\n- c\n- d"
                        {:ordered-list-delimiters #{} :bullet-list-markers #{}}))))
  (testing "only with the elements that are allowed"
    (is (= [[:p {} "1. a" [:br {}] "2. b"]]
           (html/hiccup "1. a\n2. b" {:allowed-tags #{:p :br}}))))
  (testing "as text and as Markdown"
    (is (= "Songs:\n\n1. Intro\n2. Song\n\n- a\n- b"
           (html/text "Songs:\n01. Intro\n02. Song\n* a\n* b")))
    (is (= "1. Intro\n2. Song"
           (html/markdown "1. Intro\n2. Song")))))

(deftest rules
  (testing "a line of dashes in plain text"
    (is (= [[:p {} "above"] [:hr {}] [:p {} "below"]]
           (html/hiccup "above\n-----\nbelow")))
    (is (= [[:hr {}] [:hr {}] [:hr {}] [:hr {}]]
           (html/hiccup (str "* * *\n___\n=====\n" (apply str (repeat 3 (char 0x2014))))))
        "of other characters, with or without spaces between")
    (is (= [[:p {} "--" [:br {}] "--- more ---" [:br {}] "-=-"]]
           (html/hiccup "--\n--- more ---\n-=-"))
        "but not too few, with text, or mixed"))
  (testing "in HTML, as the only text of a paragraph"
    (is (= [[:p {} "above"] [:hr {}] [:p {} "below"]]
           (html/hiccup "<p>above</p><p>---</p><p>below</p>"))))
  (testing "in HTML, as text of its own between line breaks"
    (is (= [[:p {} "above"] [:hr {}] [:p {} "below" [:br {}] "more"]]
           (html/hiccup "<p>above<br>\n-----<br>below<br>more</p>"))
        "which parts a paragraph")
    (is (= ["above" [:hr {}] "below"]
           (html/hiccup "above<br><br>-----<br><br>below"))
        "and takes the line breaks next to it")
    (is (= [[:div {} "above" [:hr {}] [:b {} "below"]]]
           (html/hiccup "<div>above<br>***<br><b>below</b></div>"))
        "inside an element that an hr can stand in"))
  (testing "but not all text of dashes in HTML"
    (is (= [[:p {} "a --- b"]] (html/hiccup "<p>a --- b</p>")))
    (is (= [[:pre {} "---"] [:p {} [:code {} "---"]] [:h2 {} "---"]]
           (html/hiccup "<pre>---</pre><p><code>---</code></p><h2>---</h2>"))))
  (testing "by the options"
    (is (= [[:p {} "---"] [:hr {}]]
           (html/hiccup "---\n\n+++" {:rule-characters #{\+}})))
    (is (= [[:hr {}] [:p {} "--"]]
           (html/hiccup "----\n\n--" {:rule-length 4})))
    (is (= [[:p {} "---"]] (html/hiccup "<p>---</p>" {:rule-characters #{}}))))
  (testing "as text and as Markdown"
    (is (= "above\n\nbelow" (html/text "above\n-----\nbelow")))
    (is (= "above\n\n---\n\nbelow" (html/markdown "above\n=====\nbelow")))))

(deftest bare-addresses
  (testing "a URL, an address that starts with www. and an email address"
    (is (= [[:p {} "See " [:a {:href "https://example.com/a?b=c#d"} "https://example.com/a?b=c#d"]
             " and " [:a {:href "http://www.example.com/x"} "www.example.com/x"]
             " or " [:a {:href "mailto:ann@example.com"} "ann@example.com"]]]
           (html/hiccup "See https://example.com/a?b=c#d and www.example.com/x or ann@example.com"))))
  (testing "without the punctuation after it"
    (is (= [[:p {} "At " [:a {:href "https://example.com/a"} "https://example.com/a"] ". Or ("
             [:a {:href "http://www.example.com"} "www.example.com"] "), "
             [:a {:href "mailto:ann@example.com"} "ann@example.com"] "."]]
           (html/hiccup "At https://example.com/a. Or (www.example.com), ann@example.com.")))
    (is (= [[:p {} "(" [:a {:href "https://example.com/a_(b)"} "https://example.com/a_(b)"] ") "
             [:a {:href "https://example.com/?q=1"} "https://example.com/?q=1"] "&amp;"]]
           (html/hiccup "(https://example.com/a_(b)) https://example.com/?q=1&amp;" {:plain-text? true}))
        "but with a bracket that it opens, and without a character reference"))
  (testing "whatever comes before it but a letter or a digit"
    (is (= [[:p {} (str (char 0x3010) "HP" (char 0x3011)) [:a {:href "https://example.jp/"} "https://example.jp/"]]]
           (html/hiccup (str (char 0x3010) "HP" (char 0x3011) "https://example.jp/"))))
    (is (= [[:p {} "xhttps://example.com awww.example.com"]]
           (html/hiccup "xhttps://example.com awww.example.com"))))
  (testing "only an address that a browser could follow, on a domain"
    (is (= [[:p {} "http://localhost:3000 ftp://example.com www.x https://exa_mple.com ann@example ann@example.co_"]]
           (html/hiccup "http://localhost:3000 ftp://example.com www.x https://exa_mple.com ann@example ann@example.co_"))))
  (testing "in the text of HTML, but not in a link or in code"
    (is (= [[:p {} "See " [:a {:href "https://example.com/"} "https://example.com/"] " or "
             [:a {:href "https://example.org/"} "https://example.net"] " "
             [:code {} "https://example.com/"] " " [:b {} [:a {:href "mailto:ann@example.com"} "ann@example.com"]]]]
           (html/hiccup (str "<p>See https://example.com/ or <a href=https://example.org/>https://example.net</a> "
                             "<code>https://example.com/</code> <b>ann@example.com</b></p>")))))
  (testing "with the URL as :url-fn and :element-fn give it"
    (is (= [[:p {} [:a {:href "https://example.com/?from=app" :rel "nofollow"} "https://example.com/"]]]
           (html/hiccup "https://example.com/"
                        {:url-fn     #(str % "?from=app")
                         :element-fn #(cond-> % (= :a (first %)) (assoc-in [1 :rel] "nofollow"))}))))
  (testing "as it's written, when :plain-text?"
    (is (= [[:p {} [:a {:href "https://example.com/?a=1&amp;b=2"} "https://example.com/?a=1&amp;b=2"] " <b>"]]
           (html/hiccup "https://example.com/?a=1&amp;b=2 <b>" {:plain-text? true}))))
  (testing "by the options"
    (is (= [[:p {} "https://example.com " [:a {:href "https://www.example.com"} "www.example.com"] " ann@example.com"]]
           (html/hiccup "https://example.com www.example.com ann@example.com"
                        {:autolinks #{:www} :www-scheme "https"})))
    (is (= [[:p {} [:a {:href "ftp://example.com/a"} "ftp://example.com/a"] " https://example.com"]]
           (html/hiccup "ftp://example.com/a https://example.com"
                        {:autolink-schemes #{"ftp"} :allowed-schemes #{"ftp"}})))
    (is (= [[:p {} [:a {:href "https://example.com/a."} "https://example.com/a."]]]
           (html/hiccup "https://example.com/a." {:autolink-trailing #{}})))
    (is (= [[:p {} [:code {} [:a {:href "https://example.com/"} "https://example.com/"]]]]
           (html/hiccup "<p><code>https://example.com/</code></p>" {:literal-tags #{}})))
    (is (= [[:p {} "www.example.com ann@example.com"]]
           (html/hiccup "www.example.com ann@example.com" {:allowed-schemes #{"https"}}))
        "and only with a scheme that's allowed")
    (is (= [[:p {} "https://example.com"]]
           (html/hiccup "https://example.com" {:allowed-tags #{:p}}))
        "and only when a link is"))
  (testing "as text and as Markdown"
    (is (= "See www.example.com/a, ann@example.com and https://example.com"
           (html/text "See www.example.com/a, ann@example.com and https://example.com" {:links? true}))
        "where an address isn't said twice")
    (is (= "See site (https://example.com/)"
           (html/text "See <a href=https://example.com/>site</a>" {:links? true})))
    (is (= "[www.example.com](http://www.example.com)"
           (html/markdown "www.example.com")))))

(deftest text-with-inline-elements
  (testing "is read by its lines when it has several"
    (is (= [[:p {} long-line] [:p {} "Host: Ann" [:br {}] "Hear it in " [:a {:href "https://example.com/"} "the app"] "."]]
           (html/hiccup (str long-line "\nHost: Ann\nHear it in <a href=https://example.com/>the app</a>.\n"))))
    (is (= [[:ol {} [:li {} [:b {} "one"]] [:li {} "two " [:i {} "too"]]] [:hr {}]]
           (html/hiccup "1. <b>one</b>\n2. two <i>too</i>\n---"))
        "lists and rules too"))
  (testing "but HTML with a block or a line break in it isn't"
    (is (= [[:p {} "one\ntwo"]] (html/hiccup "<p>one\ntwo</p>")))
    (is (= ["one\ntwo" [:br {}] "three"] (html/hiccup "one\ntwo<br>three"))))
  (testing "nor text on one line"
    (is (= ["Hi " [:b {} "there"] "\n"] (html/hiccup "Hi <b>there</b>\n"))))
  (testing "by the :inline-tags"
    (is (= ["one\n" [:b {} "two"]] (html/hiccup "one\n<b>two</b>" {:inline-tags #{:a}})))))

(deftest rules-and-links-in-plain-text-alone
  (let [opts {:rules-in-html? false :autolinks-in-html? false}]
    (is (= [[:p {} "https://example.com"] [:p {} "---"]]
           (html/hiccup "<p>https://example.com</p><p>---</p>" opts))
        "HTML stays as it's written")
    (is (= [[:p {} [:a {:href "https://example.com"} "https://example.com"]] [:hr {}]]
           (html/hiccup "https://example.com\n---" opts))
        "while plain text gets them")
    (is (= [[:p {} "one"] [:hr {}] [:p {} [:b {} "two"] " https://example.com"]]
           (html/hiccup "one\n---\n<b>two</b> https://example.com" opts))
        "and HTML that's read by its lines gets its rules")))

(deftest text-outside-any-block
  (let [opts {:bare-text-fn html/paragraphs}]
    (testing "becomes a paragraph, with its inline elements and line breaks"
      (is (= [[:p {} "Notes."] [:hr {}] [:p {} "Hosted by Ann."]]
             (html/hiccup "Notes.<hr><p>Hosted by Ann.</p>" opts)))
      (is (= [[:p {} "Hi " [:b {} "there"]]] (html/hiccup " Hi <b>there</b>\n" opts))
          "without the whitespace at its ends")
      (is (= [[:p {} "one" [:br {}] [:br {}] "two"]] (html/hiccup "one<br><br>two" opts)))
      (is (= [[:p {} "one"] [:p {} "two"] [:p {} "three"]] (html/hiccup "<p>one</p>two<p>three</p>" opts))
          "between two blocks too"))
    (testing "with its rules and its links"
      (is (= [[:p {} "above"] [:hr {}] [:p {} "See " [:a {:href "https://example.com"} "https://example.com"]]]
             (html/hiccup "above<br>-----<br>See https://example.com" opts))))
    (testing "unless it holds no text"
      (is (= [[:p {} "one"] [:br {}] [:img {:src "https://example.com/a.png"}] "\n" [:p {} "two"]]
             (html/hiccup "<p>one</p><br><img src=https://example.com/a.png>\n<p>two</p>" opts))))
    (testing "nor does an element with a block in it, or the text in an element"
      (is (= [[:p {} "one"] [:span {} [:p {} "two"]]] (html/hiccup "one<span><p>two</p></span>" opts)))
      (is (= [[:div {} "one" [:br {}] "two"]] (html/hiccup "<div>one<br>two</div>" opts))))
    (testing "by the :inline-tags"
      (is (= [[:p {} "one"] [:b {} "two"]] (html/hiccup "one <b>two</b>" (assoc opts :inline-tags #{:a})))))
    (testing "as text and as Markdown"
      (is (= "one\n\ntwo" (html/text "<div>one</div>two" opts)))
      (is (= "one\n\n**two**" (html/markdown "<p>one</p><br><b>two</b>" opts)))))
  (testing "ends a paragraph at its line breaks, which are left out"
    (is (= [[:p {} "one" [:br {}] "two"] [:p {} "three"]]
           (html/hiccup "<br><br>one<br>two<br>\n<br>three<br><br><br>" {:bare-text-fn #(html/paragraphs % 2)})))
    (is (= [[:p {} "one"] [:img {:src "https://example.com/a.png"}] [:p {} "two"]]
           (html/hiccup "one<br><br><img src=https://example.com/a.png><br><br>two" {:bare-text-fn #(html/paragraphs % 2)}))
        "but for what holds no text")
    (is (= [[:p {} "one"] [:p {} "two"]] (html/hiccup "one<br>two" {:bare-text-fn #(html/paragraphs % 1)}))))
  (testing "is what any :bare-text-fn gives, sanitized with the rest"
    (is (= [[:blockquote {} "Hi " [:b {} "there"]] [:p {} "Bye"]]
           (html/hiccup "Hi <b onclick=x()>there</b><p>Bye</p>" {:bare-text-fn #(into [:blockquote.x {:onclick "x()"}] %)}))
        "an element")
    (is (= ["Hi" "!" [:p {} "Bye"]]
           (html/hiccup "Hi<p>Bye</p>" {:bare-text-fn #(list (first %) [:script "x()"] "!")}))
        "or nodes")
    (is (= [[:p {} "Bye"]] (html/hiccup "Hi<p>Bye</p>" {:bare-text-fn (constantly nil)}))
        "or nothing")
    (is (= [["Hi " [:b {:onclick "x()"} "there"] "\n"]]
           (let [seen (atom [])]
             (html/hiccup "Hi <b onclick=x()>there</b>\n<p>Bye</p>\n" {:bare-text-fn #(do (swap! seen conj %) %)})
             @seen))
        "given each run that holds text, as it's parsed"))
  (testing "stays as it's written without a :bare-text-fn"
    (is (= ["Hi " [:b {} "there"]] (html/hiccup "Hi <b>there</b>")))
    (is (= "Hi <b>there</b>" (html/sanitize "Hi <b>there</b>")))))

(deftest text-as-its-written
  (testing "with verbatim, as before plain text was read by its lines"
    (let [text (str long-line "\n1. one\n2. two\n---\n- a\n- b\nhttps://example.com")]
      (is (= [(into [:p {}] (interpose [:br {}] (str/split-lines text)))]
             (html/hiccup text html/verbatim))))
    (is (= ["one\n" [:b {} "two"] " https://example.com" [:br {}] "---"]
           (html/hiccup "one\n<b>two</b> https://example.com<br>---" html/verbatim))))
  (testing "Hiccup stays as it's built"
    (is (= [[:p {} "1. one\n2. two https://example.com"] [:p {} "---"]]
           (html/hiccup [[:p "1. one\n2. two https://example.com"] [:p "---"]])))))
