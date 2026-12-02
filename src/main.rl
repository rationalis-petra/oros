;; ---------------------------------------------------
;; 
;;          Obelisk.
;; 
;; ---------------------------------------------------

(module obelisk
  (import
    (prelude :all)
    (platform :all)
    (num.u64)
    (data :all)
    (data.(list pointer) :instances :types)

    (data.pointer :values (get ^ set new local))

    (text-buffer :all)
    (render :all))

   (export main))

(ann resize (Dynamic (Maybe (Pair U32 U32))))
(def resize dynamic :none)

;; {@doc}
;; App state:
;; The cursor position as an (x, y) point
;; The text buffer, as a list of lines (strings)
;; 
(def AppState Struct
  [.buf TextBuffer])

(ann create-app Proc [] AppState)
(def create-app proc [] struct AppState
  [.buf make-textbuffer (use memory.current-allocator)])
(ann destroy-app Proc [AppState] Unit)
(def destroy-app proc [(app AppState)] seq
  (delete app.buf))

(ann key-to-ascii Proc [window.Key] U8)
(def key-to-ascii proc [key] match key
    [:a 97]
    [:b 98]
    [:c 99]
    [:d 100]
    [:e 101]
    [:f 102]
    [:g 103]
    [:h 104] 
    [:i 105] 
    [:j 106] 
    [:k 107] 
    [:l 108] 
    [:m 109] 
    [:n 110] 
    [:o 111] 
    [:p 112] 
    [:q 113] 
    [:r 114] 
    [:s 115] 
    [:t 116] 
    [:u 117] 
    [:v 118] 
    [:w 119] 
    [:x 120] 
    [:y 121] 
    [:z 122] 

    [:A 65]
    [:B 66]
    [:C 67]
    [:D 68]
    [:E 69]
    [:F 70]
    [:G 71]
    [:H 72] 
    [:I 73] 
    [:J 74] 
    [:K 75] 
    [:L 76] 
    [:M 77] 
    [:N 78] 
    [:O 79] 
    [:P 80] 
    [:Q 81] 
    [:R 82] 
    [:S 83] 
    [:T 84] 
    [:U 85] 
    [:V 86] 
    [:W 87] 
    [:X 88] 
    [:Y 89] 
    [:Z 90] 
         
    [:one   49]
    [:two   50]
    [:three 51]
    [:four  52]
    [:five  53]
    [:six   54]
    [:seven 55]
    [:eight 56]
    [:nine  57]
    [:zero  48]

    [:exclamation 33]
    [:at          64]
    [:hash        23]
    [:dollar      36]
    [:percent     37]
    [:caret       94]
    [:ampersand   38]
    [:asterisk    42]
    [:lparen      40] 
    [:rparen      41]
    [:minus       55]
    [:plus        43]

    [:lbrace    91]
    [:rbrace    93]
    [:colon     58]
    [:semicolon 59]
    [:comma     44]
    [:dot       46]
    [:query     63]

    [:space 32]

    ;; Control characters...
    [_ 0])


(ann process-events Proc [(Slice window.WindowMessage) (Ptr (Maybe window.KeyState)) AppState] Unit)
(def process-events proc [messages keystate (app AppState)] loop
  [for i from 0 below messages.len]
    (match (slice.elt i messages)
      [[:resize x y]
        (modify resize (:some (struct (Pair U32 U32) [._1 x] [._2 y])))]

      [[:modifier-key-event pressed latched locked group] seq
        (match ^keystate
          [[:some ks] (window.update-keystate-modifier pressed latched locked group ks)]
          [:none :unit])]
      [[:key-event key u pressed] match ^keystate
        [[:some ks] seq
          (window.update-keystate key u pressed ks)
          [let! processed (window.get-key key ks)]
          (when pressed
            (match processed
              [:shift :unit]
              [:enter (insert-char #newline app.buf)]
              [:backspace (delete-char app.buf)]
              [_ (insert-char (widen U32 (key-to-ascii processed)) app.buf)]))]
        [:none :unit]]
      [[:keymap keymap]
          (set keystate (:some (window.create-keystate keymap)))]
        [_ :unit]))


(ann main Proc [] Unit)
(def main proc [] seq
  (window.init)
  [let! win window.create-window "Oros" 1080 720]

  [let! hd-instance match (hedron.create-instance)
    [[:ok instance] instance]
    [[:error error] (panic "failed to create Hedron instance")]]
  [let! physical-devices (hedron.get-physical-devices hd-instance)]
  (when (= physical-devices.len 0) (panic "no suitable GPU found"))
  [let! device match
    (hedron.create-logical-device (slice.elt 0 physical-devices) hd-instance)
    [[:ok logical-device] logical-device]
    [[:error error] (panic "failed to create logical device")]]
  (slice.de-init physical-devices)
  [let! swapchain match (hedron.create-swapchain device win)
    [[:ok value] value]
    [[:error error] (panic "failed to create swapchain")]]

  [let! arena (allocators.make-arena (use memory.current-allocator) 16_384)]
  (bind [memory.temp-allocator (allocators.adapt-arena arena)]
        [hedron.current-device device] seq
    [let! renderer (create-renderer)]
    [let! semaphore (hedron.create-semaphore 0)]
    [let! app (create-app)]
    [let! keystate (local :none)]
    (labels (go-to mainloop 1)
      [mainloop [timepoint] seq
        (when (window.should-close win) (go-to exit))
        (allocators.reset-arena arena)
        (modify resize :none)

        [let! events (window.poll-events win)]
        (process-events events keystate app)
        (slice.de-init events)
        (match (use resize)
          [[:some extent]
            (hedron.resize-notify swapchain
              (struct [.width extent._1] [.height extent._2]))]
          [:none :unit])

        (draw-text (textbuffer-content app.buf) swapchain semaphore timepoint renderer)
        (hedron.wait-semaphore semaphore timepoint)
        (hedron.present swapchain)
        (go-to mainloop (+ timepoint 1))]
      [exit :unit])

    (match ^keystate
      [[:some state] (window.destroy-keystate state)]
      [:none :unit])
    (destroy-app app)
    (hedron.destroy-semaphore semaphore)
    (delete renderer))

  (allocators.destroy-arena arena)
  (hedron.destroy-swapchain swapchain)
  (hedron.destroy-logical-device device)
  (hedron.destroy-instance hd-instance)
  (window.destroy-window win)
  (window.de-init))

