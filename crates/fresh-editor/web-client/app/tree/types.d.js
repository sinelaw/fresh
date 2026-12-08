// Types of the tree UI library (loaded with `inty --lib`, before the host's
// own declarations, which may use them: Ev, Ctx, Builder, ...).

// ------------------------------------------------------------------ newtypes
// Construct and unwrap them with the casts exported by "#tree-ids" (./ids.js).

/** A UI backend element handle. */
/** nominal type Handle = Number */
/** Index into a description buffer. */
/** nominal type NodeIx = Number */

/** A key/value pair of strings (attributes, styles, properties). */
/** type KS = { key: String, value: String } */

// ------------------------------------------------------------------ events
// What a listener receives (./dom.js enriches the browser's event with the
// box of the element listening and of the one the keyboard is on, its
// scroll, a field's value and whether the user is typing).

/** type Ev = {
 *   clientX: Number, clientY: Number, offsetX: Number, offsetY: Number,
 *   movementX: Number, movementY: Number, button: Number, buttons: Number, pointerId: Number, pointerType: String, isPrimary: Boolean,
 *   deltaX: Number, deltaY: Number, key: String, code: String,
 *   shiftKey: Boolean, ctrlKey: Boolean, metaKey: Boolean, altKey: Boolean, repeat: Boolean, timeStamp: Number,
 *   detail: Number, typing: Boolean, terminal: Boolean, onControl: Boolean, value: String, checked: Boolean, caret: Number,
 *   first: Boolean, inside: Boolean,
 *   targetLeft: Number, targetTop: Number, targetWidth: Number, targetHeight: Number,
 *   activeLeft: Number, activeTop: Number, activeWidth: Number, activeHeight: Number,
 *   scrollLeft: Number, scrollTop: Number,
 *   preventDefault: () => Undefined, stopPropagation: () => Undefined,
 * } */

// ------------------------------------------------------------------ canvas

/** An element of the DOM backend (./dom.js): inty's DOM element, whose 2D context is the painters' `Ctx`. */
/** type DomNode = Element<DomNode> */
/** A painter's 2D context: the browser's (inty's DOM declarations), whose
 * methods are called on it. Gradients go in fillStyle and strokeStyle. */
/** type Ctx = CanvasRenderingContext2D<DomNode> */

// ------------------------------------------------------------- descriptions
// See ./tree.js. Descriptions are flat (parent index, not nested children),
// which keeps them cheap to rebuild and easy to type.

/** type Listener = { event: String, fn: (Ev) => Undefined } */
/** type Painter = (Ctx, Number, Number) => Undefined */
/** type Desc = {
 *   parent: NodeIx,
 *   type: String,
 *   key: String,
 *   cls: String,
 *   text: String,
 *   attrs: KS[],
 *   styles: KS[],
 *   props: KS[],
 *   on: Listener[],
 *   paint: Painter,
 *   canvas: Boolean,
 *   node: DomNode[],
 * } */

/** type Builder = {
 *   open: (String, String, String) => Undefined,
 *   close: () => Undefined,
 *   leaf: (String, String, String, String) => Undefined,
 *   text: (String) => Undefined,
 *   attr: (String, String) => Undefined,
 *   style: (String, String) => Undefined,
 *   prop: (String, String) => Undefined,
 *   on: (String, (Ev) => Undefined) => Undefined,
 *   canvas: (String, String, Painter) => Undefined,
 *   place: (String, DomNode) => Undefined,
 *   nodes: () => Desc[],
 * } */

/** type Backend = {
 *   create: (String, String) => Handle,
 *   root: () => Handle,
 *   setText: (Handle, String) => Undefined,
 *   setClass: (Handle, String) => Undefined,
 *   setAttr: (Handle, String, String) => Undefined,
 *   removeAttr: (Handle, String) => Undefined,
 *   setStyle: (Handle, String, String) => Undefined,
 *   setProp: (Handle, String, String) => Undefined,
 *   append: (Handle, Handle) => Undefined,
 *   insert: (Handle, Handle, Handle) => Undefined,
 *   remove: (Handle) => Undefined,
 *   listen: (Handle, String, (Ev) => Undefined) => Undefined,
 *   paint: (Handle, Painter) => Undefined,
 *   adopt: (DomNode, String) => Handle,
 *   frame: (() => Undefined) => Undefined,
 * } */
