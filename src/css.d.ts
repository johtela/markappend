/**
 * Allow importing CSS files as modules. The bundler (LiTScript) handles the
 * actual inclusion of the stylesheet, so TypeScript only needs to know that
 * the module exists.
 */
declare module '*.css' {
    const content: string
    export default content
}
