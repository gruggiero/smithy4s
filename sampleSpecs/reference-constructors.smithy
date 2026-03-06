namespace smithy4s.example

// Demonstrates reference constructors with various configurations.
//
// Resource references (e.g. @references([{resource: City}])) are intentionally
// NOT generated because resource shapes do not produce Scala types, so the
// generated constructors would not compile.
//
// Structure-to-structure reference constructors are tested in RendererSpec
// using loadModel (with validation disabled) since Smithy's built-in
// @references validator rejects structure targets at ERROR level.
