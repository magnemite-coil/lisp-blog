import { StrictMode } from 'react'
import { createRoot } from 'react-dom/client'
import './styles/index.css'
import App from './App.tsx'
import { setupGlobalErrorHandler } from './utils/errorMonitor'

// グローバルエラーハンドラーを設定
setupGlobalErrorHandler()

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <App />
  </StrictMode>,
)
