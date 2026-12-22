import path from "node:path";

const tailwind3ColorsPlugin = path.resolve("postcss-tailwind3-colors.cjs");

export default {
  plugins: {
    [tailwind3ColorsPlugin]: {},
    "@tailwindcss/postcss": {},
  },
};
