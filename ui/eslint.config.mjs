import js from "@eslint/js";
import globals from "globals";

export default [
  js.configs.recommended,
  {
    files: ["bootstrap.js"],
    languageOptions: {
      sourceType: "script",
      globals: { ...globals.browser, Elm: "readonly" },
    },
    rules: { "no-var": "error", "prefer-const": "error", eqeqeq: "error" },
  },
  {
    files: ["tests/*.mjs", "tools/*.mjs"],
    languageOptions: { globals: globals.node },
  },
];
