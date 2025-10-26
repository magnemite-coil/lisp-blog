/** @type {import('tailwindcss').Config} */
module.exports = {
  content: [
    "./index.html",
    "./src/**/*.{js,ts,jsx,tsx}",
  ],
  theme: {
    extend: {
      colors: {
        'tumblr-blue': '#00b8ff',
        'tumblr-blue-dark': '#0090cc',
        'tumblr-navy': '#001935',
        'tumblr-navy-light': '#003d5c',
        // エディタ用ダークモードカラー
        'editor': {
          'bg-primary': '#111827',
          'bg-secondary': '#1f2937',
          'bg-tertiary': '#374151',
          'bg-hover': '#4b5563',
          'text-primary': '#f9fafb',
          'text-secondary': '#d1d5db',
          'text-muted': '#9ca3af',
          'border': '#374151',
        },
      },
    },
  },
  plugins: [
    require('@tailwindcss/typography'),
  ],
}
