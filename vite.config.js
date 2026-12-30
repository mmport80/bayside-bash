import { defineConfig } from 'vite'
import elm from 'vite-plugin-elm'
import { VitePWA } from 'vite-plugin-pwa'

export default defineConfig({
  // GitHub Pages serves the game from /bayside-bash/; local dev and the phone test use /
  base: process.env.BASE_PATH || '/',
  plugins: [
    elm(),
    VitePWA({
      registerType: 'autoUpdate',
      includeAssets: ['icons/apple-touch-icon.png'],
      workbox: { globPatterns: ['**/*.{js,css,html,png,json}'], maximumFileSizeToCacheInBytes: 4000000 },
      manifest: {
        name: 'Bayside Bash',
        short_name: 'Bayside Bash',
        display: 'standalone',
        orientation: 'portrait',
        background_color: '#141220',
        theme_color: '#141220',
        icons: [
          { src: 'icons/icon-192.png', sizes: '192x192', type: 'image/png' },
          { src: 'icons/icon-512.png', sizes: '512x512', type: 'image/png' },
          { src: 'icons/icon-512.png', sizes: '512x512', type: 'image/png', purpose: 'maskable' },
        ],
      },
    }),
  ],
})
