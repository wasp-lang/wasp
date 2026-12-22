/*
The CSS modules in `web/` read colors with the Tailwind 3 `theme()` function:
  theme("colors.wasp.yellow-dark") -> var(--color-wasp-yellow-dark)
*/
const COLOR_REFERENCE = /theme\("colors\.([\w.-]+)"\)/g;

module.exports = () => ({
  postcssPlugin: "tailwind3-colors",
  Declaration(declaration) {
    declaration.value = declaration.value.replace(
      COLOR_REFERENCE,
      (_, color) => `var(--color-${color.replaceAll(".", "-")})`,
    );
  },
});
module.exports.postcss = true;
