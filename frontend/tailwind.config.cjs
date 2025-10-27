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
        // Synthwave '84 カラーパレット
        'synthwave': {
          'bg-primary': '#262335',
          'bg-secondary': '#2a2139',
          'bg-tertiary': '#34294f',
          'bg-hover': '#3d3352',
          'text-primary': '#c9c5bc',
          'text-secondary': '#b8b8b8',
          'text-muted': '#848bbd',
          'border': '#34294f',
          'neon-pink': '#ff7edb',
          'neon-cyan': '#36f9f6',
          'neon-yellow': '#fede5d',
          'neon-green': '#72f1b8',
          'neon-orange': '#fe4450',
          'neon-purple': '#b381c5',
        },
      },
    },
  },
  plugins: [
    require('@tailwindcss/typography'),
  ],
}
