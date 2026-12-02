(module render
  (import
    (prelude :all)
    core.debug
    num.(u64 address)
    (platform :values (hedron filesystem))
    (data :all)
    (data.pointer :all)
    (loaders.qoi :as qoi :instances :values (Pixel)))

  (export
    Renderer
    create-renderer
    delete-renderer
    draw-text))

(def CharCell Struct
  [.x U32]
  [.y U32]
  [.index U32]
  [.pad U32])

(def Vec2 Struct [.x F32] [.y F32])
(def Vertex Struct
  [.pos Vec2]
  [.texture-coord Vec2])

(def GridParameters Struct
  [.pos Vec2]
  [.size Vec2]
  [.ncols U32]
  [.nrows U32]
  [.vertex-address hedron.DeviceAddress]
  [.character-address hedron.DeviceAddress])

(def DeviceAllocator Ptr (Struct
  [.heap hedron.DeviceHeap]
  [.bump U64]))

(def FontAtlas Struct
  [.texture hedron.Texture]
  [.heap hedron.TextureHeap])

(def Renderer Opaque Renderer Struct
  [.shared-allocator DeviceAllocator]
  [.shared-heap hedron.DeviceHeap]
  [.vertex-memory hedron.SharedRange]
  [.index-memory hedron.SharedRange]
  [.character-memory hedron.SharedRange]
  [.instances (List CharCell)]
  [.texture-descriptor-heap hedron.DeviceHeap]
  [.sampler-descriptor-heap hedron.DeviceHeap]
  [.font-atlas FontAtlas]
  [.pipeline hedron.Pipeline])

(ann create-device-allocator Proc [hedron.DeviceHeap] DeviceAllocator)
(def create-device-allocator proc [heap]
  [preserve-dyn-memory]
  (local (struct
    [.heap heap]
    [.bump 0])))

(ann device-addr-inc Proc [hedron.DeviceAddress U64] hedron.DeviceAddress)
(def device-addr-inc proc [addr offset]
  (into hedron.DeviceAddress
    (address.inc (out-of hedron.DeviceAddress addr) offset)))

(ann alloc-shared Proc [DeviceAllocator U64] hedron.SharedRange)
(def alloc-shared proc [allocator size] seq
  [let! range struct hedron.SharedRange
    [.device (device-addr-inc ^allocator.heap.range.device ^allocator.bump)]
    [.host (address.inc ^allocator.heap.range.host ^allocator.bump)]
    [.memsize size]]
  (set allocator (struct ^allocator [.bump (+ size ^allocator.bump)]))
  range)

(ann device-range Proc [hedron.SharedRange] hedron.DeviceRange)
(def device-range proc [range]
  (struct hedron.DeviceRange
    [.address range.device]
    [.memsize range.memsize]))

(ann copy-to-shared All [A] Proc [hedron.SharedRange (Slice A)] Unit)
(def copy-to-shared all [A] proc [range source] seq
  [let! destination struct (Slice A)
    [.addr range.host]
    [.len source.len]]
  (slice.copy-to destination source)
  :unit)

(def load-shader-code proc [filename] seq
  [let! file match (filesystem.open-file filename :read)
    [[:ok file] file]
    [[:error errcode] (panic "failed to open shader file")]]
  [let! chunk filesystem.read-chunk file :none]
  (filesystem.close-file file)
  (struct (Slice U32)
    [.addr chunk.data.addr]
    [.len (/ chunk.len 4)]))

(def create-pipeline proc [] seq
  [let! colour-targets list.list
    (struct hedron.ColourTarget
      [.format :bgra8-srgb]
      [.blend :none]
      [.write-mask #b_1111])]
  [let! raster-description struct hedron.RasterDescription
    [.cull :none]
    [.depth-format :none]
    [.depth-bias :none]
    [.stencil-format :none]
    [.colour-targets (list.view-slice colour-targets)]]
  [let! vertex-ir (load-shader-code "resources/shaders/text/text.vert.spv")]
  [let! fragment-ir (load-shader-code "resources/shaders/text/text.frag.spv")]
  [let! pipeline hedron.create-graphics-pipeline
    (:vertex-ir vertex-ir)
    fragment-ir
    raster-description]
  (slice.de-init vertex-ir)
  (slice.de-init fragment-ir)
  (list.de-init colour-targets)
  pipeline)

(def init-char-instances proc [] seq
  [let! instances list.init {CharCell} 400 400]
  (loop [for index from 0 below 400]
    (list.eset index
      (struct CharCell
        [.x (narrow U32 (u64.mod index 20))]
        [.y (narrow U32 (/ index 20))]
        [.index 27]
        [.pad 0])
      instances))
  instances)

(ann char-translate Proc [U8] U32)
(def char-translate proc [char]
  cond
    [(and (>= char 97) (<= char 122)) (- (widen U32 char) 97)]
    [(and (>= char 65) (<= char 90)) (- (widen U32 char) 35)]
    [(and (>= char 48) (<= char 57)) (+ (widen U32 char) 12)]
    [:true 27])

(ann update-char-instances Proc [(Slice U8) (List CharCell)] Unit)
(def update-char-instances proc [text instances] seq
  (loop [for index from 0 below 400]
    [let! glyph-index
      (if (< index text.len)
        (char-translate (slice.elt index text))
        27)]
    [let! cell (list.elt index instances)]
    (list.eset index (struct cell [.index glyph-index]) instances)))

(ann create-font-atlas Proc [DeviceAllocator hedron.DeviceHeap hedron.DeviceHeap] FontAtlas)
(def create-font-atlas proc [allocator texture-descriptors sampler-descriptors] seq
  ;(debug.debug-break)
  [let! image match (qoi.load-image "resources/fonts/profont-windows.qoi" :rgba)
    [[:ok loaded] loaded]
    [[:error code] (panic "failed to load font")]]
  [let! width image.width]
  [let! height image.height]
  [let! pixel-count image.pixels.len]
  [let! upload-memory alloc-shared allocator (* pixel-count (size-of Pixel))]
  (copy-to-shared upload-memory (list.view-slice image.pixels))

  [let! texture-description struct hedron.TextureDescription
    [.shape :two-d]
    [.extent (tile [width height 1])]
    [.mip-levels 1]
    [.layer-count 1]
    [.format :rgba8-unorm]
    [.format-is-mutable :false]
    [.usage (flags hedron.TextureUsage:sampled hedron.TextureUsage:transfer-destination)]]
  [let! texture-size hedron.texture-size-align texture-description]
  [let! texture-heap hedron.create-texture-heap texture-size.size]
  [let! texture hedron.create-texture texture-description texture-heap 0]

  [let! descriptor-description struct hedron.TextureDescriptorDescription
    [.format :none]
    [.aspect :colour]
    [.base-mip 0]
    [.mip-count 0]
    [.base-layer 0]
    [.layer-count 0]]
  (hedron.write-texture-descriptor texture-descriptors.range.host texture :sampled descriptor-description)
  (hedron.write-sampler-descriptor sampler-descriptors.range.host
    (struct hedron.SamplerDescription
      [.min-filter :nearest]
      [.mag-filter :nearest]
      [.mip-filter :nearest]
      [.address-u :clamp-to-edge]
      [.address-v :clamp-to-edge]
      [.address-w :clamp-to-edge]
      [.anisotropic :false]
      [.comparison :=]))

  [let! copy-description struct hedron.TextureCopyDescription
    [.mip-level 0]
    [.base-slice 0]
    [.slice-count 1]
    [.offsed (tile [0 0 0])]
    [.extent (tile [width height 1])]
    [.row-pitch-bytes 0]
    [.slice-pitch-bytes 0]]
  [let! command-buffer (hedron.start-recording)]
  (hedron.copy-memory-to-texture command-buffer (device-range upload-memory) texture copy-description)
  [let! upload-semaphore hedron.create-semaphore 0]
  [let! command-buffers list.list command-buffer]
  (hedron.submit-commands (list.view-slice command-buffers) upload-semaphore 1)
  (hedron.wait-semaphore upload-semaphore 1)
  (hedron.destroy-semaphore upload-semaphore)
  (list.de-init command-buffers)

  (delete image)
  (struct FontAtlas
    [.texture texture]
    [.heap texture-heap]))

(ann create-renderer Proc [] Renderer)
(def create-renderer proc [] seq
  [let! shared-heap hedron.create-device-heap 16_777_216 16 :default]
  [let! allocator create-device-allocator shared-heap]
  [let! texture-descriptor-heap hedron.create-device-heap 4096 16 :texture-descriptor]
  [let! sampler-descriptor-heap hedron.create-device-heap 4096 16 :sampler-descriptor]

  [let! vertices list.list
    (struct Vertex
      [.pos (struct Vec2 [.x -1.0] [.y -1.0])]
      [.texture-coord (struct Vec2 [.x 0.0] [.y 0.0])])
    (struct Vertex
      [.pos (struct Vec2 [.x 1.0] [.y -1.0])]
      [.texture-coord (struct Vec2 [.x 1.0] [.y 0.0])])
    (struct Vertex
      [.pos (struct Vec2 [.x 1.0] [.y 1.0])]
      [.texture-coord (struct Vec2 [.x 1.0] [.y 1.0])])
    (struct Vertex
      [.pos (struct Vec2 [.x -1.0] [.y 1.0])]
      [.texture-coord (struct Vec2 [.x 0.0] [.y 1.0])])]
  [let! indices list.list (is U16 0) 1 2 2 3 0]
  [let! instances (init-char-instances)]

  [let! vertex-memory alloc-shared allocator (* vertices.len (size-of Vertex))]
  [let! index-memory alloc-shared allocator (* indices.len (size-of U16))]
  [let! character-memory alloc-shared allocator (* instances.len (size-of CharCell))]
  (copy-to-shared vertex-memory (list.view-slice vertices))
  (copy-to-shared index-memory (list.view-slice indices))
  (copy-to-shared character-memory (list.view-slice instances))
  (list.de-init vertices)
  (list.de-init indices)

  [let! font-atlas create-font-atlas allocator texture-descriptor-heap sampler-descriptor-heap]
  [let! pipeline (create-pipeline)]

  (struct Renderer
    [.shared-allocator allocator]
    [.shared-heap shared-heap]
    [.vertex-memory vertex-memory]
    [.index-memory index-memory]
    [.character-memory character-memory]
    [.instances instances]
    [.texture-descriptor-heap texture-descriptor-heap]
    [.sampler-descriptor-heap sampler-descriptor-heap]
    [.font-atlas font-atlas]
    [.pipeline pipeline]))

(def delete-renderer instance (Delete Renderer)
  [.delete proc [renderer] seq
    (hedron.destroy-pipeline renderer.pipeline)
    (list.de-init renderer.instances)
    (hedron.destroy-texture renderer.font-atlas.texture)
    (hedron.destroy-texture-heap renderer.font-atlas.heap)
    (hedron.destroy-device-heap renderer.sampler-descriptor-heap)
    (hedron.destroy-device-heap renderer.texture-descriptor-heap)
    (hedron.destroy-device-heap renderer.shared-heap)])

(ann draw-text Proc [(Slice U8) hedron.Swapchain hedron.Semaphore U64 Renderer] Unit)
(def draw-text proc [text swapchain semaphore timepoint renderer] seq
  (update-char-instances text renderer.instances)
  (copy-to-shared renderer.character-memory (list.view-slice renderer.instances))

  [let! frame hedron.next-frame swapchain]
  [let! command-buffer (hedron.start-recording)]
  (hedron.set-texture-descriptor-heap command-buffer
    (device-range renderer.texture-descriptor-heap.range))
  (hedron.set-sampler-descriptor-heap command-buffer
    (device-range renderer.sampler-descriptor-heap.range))
  (hedron.set-pipeline command-buffer renderer.pipeline)

  [let! colour-attachments list.list
    (struct hedron.ColourAttachment
      [.view frame]
      [.load :clear]
      [.store :store]
      [.clear (tile [0.0 0.0 0.0 1.0])])]
  [let! render-description struct hedron.RenderDescription
    [.colours (list.view-slice colour-attachments)]
    [.depth :none]
    [.stencil :none]]
  (hedron.start-render-pass command-buffer render-description)
  (list.de-init colour-attachments)

  [let! arguments struct GridParameters
    [.pos (struct Vec2 [.x 0.0] [.y 0.0])]
    [.size (struct Vec2 [.x 1.0] [.y 1.0])]
    [.ncols 20]
    [.nrows 20]
    [.vertex-address renderer.vertex-memory.device]
    [.character-address renderer.character-memory.device]]
  (hedron.draw-indexed command-buffer arguments
    (device-range renderer.index-memory)
    :u16
    6
    400
    0
    0
    0)
  (hedron.end-render-pass command-buffer)

  [let! command-buffers list.list command-buffer]
  (hedron.submit-commands (list.view-slice command-buffers) semaphore timepoint)
  (list.de-init command-buffers))
