(module text-buffer
  (import
    ;; Base modules
    (prelude :all)
    (num :all)

    (platform :all)
    (data :all)
    (data.string :types)
    (data.pointer :all)

    (math :all))

  (export
    TextBuffer
    ;; Lifecycle
    make-textbuffer
    textbuffer-delete

    ;; Rendering
    populate-render-grid
    textbuffer-content

    ;; Edit/modification operations
    insert-char
    delete-char

    ;; Movement
    cursor-pos
    move-left
    move-right
    move-up
    move-down))

;; {@module Text Buffer}
;; =====================
;;  Plan:
;; ---------
;; Start with a gap buffer: fastest for smaller buffers, easy
;; to implement.
;; Later, switch to a piece tree or rope, for
;;   • Better average costs, as gap buffer can be 'spiky'
;;   • Snapshotting/concurrent access (when backed by immutable structures)
;; 
;;  Current Implementation
;; -----------------------------------------------------------------------------
;; The gap buffer is implemented as a singular array of unsigned 8-bit integers,
;;  with a 'gap', e.g. indices 0-4 may contain 'Hello', then indices 4-10 could
;;  be 'blank' or 'gap' space, which is ignored, e.g. when rendering, and finally
;;  indices 11-15 could be 'World'. To delete the letter 'o', at the end of
;;  'Hello', the 'gap' would simply grow to be indices 3-10. To replace this
;;  deleted 'o' with 'ey', the gap would be 'shrunk to take indices 5-10, with 
;;  bytes inserted at appropriate locations in the array.
;;  
;; To move the gap, bytes are simply copied from the end to the beginning (or vice-versa).
;;   This does slow traversal for large files, but should not be an issue for us
;;   for some time (it works for emacs, so...).

(def TextBufferData Struct
    [.allocator  Allocator]
    [.cursor-row U64]
    [.cursor-col U64]

    [.gap-begin  U64]
    [.gap-end    U64]
    [.bytes (Slice U8)])

(def TextBuffer Opaque TextBuffer Ptr TextBufferData)

(ann make-textbuffer Proc [Allocator] TextBuffer)
(def make-textbuffer proc [alloc] seq
  [let! initial-bufsize 1024]
  (bind [memory.current-allocator alloc]
    (into TextBuffer
      (new (struct TextBufferData
        [.allocator  alloc]
        [.cursor-row 0]
        [.cursor-col 0]

        [.gap-begin  0]
        [.gap-end    initial-bufsize]
        [.bytes      (slice.new initial-bufsize)])))))

(def textbuffer-delete instance (Delete TextBuffer)
  [.delete proc [bptr] seq
             [let! buffer ^(out-of TextBuffer bptr)]
             (bind [memory.current-allocator buffer.allocator] seq
               (slice.de-init buffer.bytes)
               (pointer.de-init (out-of TextBuffer bptr)))])

;; {@proc populate-render-grid}
;; Give a grid and a gridsize, attempt to center the cursor
;; 
;;
(ann populate-render-grid Proc [(Vec2 U16) (Vec2 U32) (Slice U8)] Unit)
(def populate-render-grid proc [size top-left data]
  :unit
  )

(ann textbuffer-content Proc [TextBuffer] (Slice U8))
(def textbuffer-content proc [bptr] seq
  [let! buffer ^(out-of TextBuffer bptr)]
  (struct (Slice U8)
    [.addr buffer.bytes.addr]
    [.len buffer.gap-begin]))

(ann insert-char Proc [U32 TextBuffer] Unit)
(def insert-char proc [codepoint bptr] seq
  [let! buffer ^(out-of TextBuffer bptr)]
  [let! gap-size (- buffer.gap-end buffer.gap-begin)]
  (when (> gap-size 0) (seq
    (slice.eset buffer.gap-begin (narrow U8 codepoint) buffer.bytes)
    (set (out-of TextBuffer bptr)
      (struct buffer
        [.gap-begin (+ buffer.gap-begin 1)]
        [.cursor-row (if (= codepoint #newline) (+ buffer.cursor-row 1) buffer.cursor-row)]
        [.cursor-col (if (= codepoint #newline) 0 (+ buffer.cursor-col 1))])))))

(ann delete-char Proc [TextBuffer] Unit)
(def delete-char proc [bptr] seq
  [let! buffer ^(out-of TextBuffer bptr)]
  (when (> buffer.gap-begin 0)
    (set (out-of TextBuffer bptr)
      (struct buffer
        [.gap-begin (- buffer.gap-begin 1)]
        [.cursor-col (if (> buffer.cursor-col 0) (- buffer.cursor-col 1) 0)]))))

(ann cursor-pos Proc [TextBuffer] (Vec2 U64))
(def cursor-pos proc [buffer] 
  (let [buf-data ^(out-of TextBuffer buffer)]
    (struct (Vec2 U64) [.x buf-data.cursor-col] [.y buf-data.cursor-row])))

(ann move-left Proc [TextBuffer] Unit)
(def move-left proc [buffer] 
  (let [buf-data ^(out-of TextBuffer buffer)]
    :unit))

(ann move-right Proc [TextBuffer] Unit)
(def move-right proc [buffer] 
  (let [buf-data ^(out-of TextBuffer buffer)]
    :unit))

(ann move-up Proc [TextBuffer] Unit)
(def move-up proc [buffer] 
  (let [buf-data ^(out-of TextBuffer buffer)]
    :unit))

(ann move-down Proc [TextBuffer] Unit)
(def move-down proc [buffer] 
  (let [buf-data ^(out-of TextBuffer buffer)]
    :unit))
