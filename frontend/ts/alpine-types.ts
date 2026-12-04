// Shared "this" shape for the Alpine magic properties the components
// under frontend/ts/ actually read. Alpine itself injects these onto
// a component's scope at runtime — never something the component
// constructs itself — so every component class below only `declare`s
// the ones it uses: a type-only promise to the compiler that the
// field exists, erased by esbuild (never emitted as a real,
// undefined-valued class field that would shadow Alpine's own).
export interface AlpineMagics {
  $el: HTMLElement;
  $refs: Record<string, HTMLElement>;
  $nextTick(callback: () => void): void;
}
