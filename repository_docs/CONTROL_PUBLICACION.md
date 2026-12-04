# Lista de comprobación antes de publicar

- [ ] Verificar derechos y licencias del código y de cada componente externo.
- [ ] Inspeccionar **contenidos** de scripts y documentación por credenciales,
      rutas personales, identificadores y referencias sensibles (no solo nombres).
- [ ] Asegurar que no se adjuntan RDS, imágenes clínicas, registros por caso,
      `.Renviron`, `.env` ni metadatos de `rsconnect`.
- [ ] Ejecutar `devtools::check(document = FALSE)` sobre esta carpeta exacta.
- [ ] Comprobar `deployment/shiny` con modelos locales en copia privada.
- [ ] Confirmar que la modificación de texto DT-08 aparece en el reporte real.
- [ ] Distinguir fechas históricas en informes de fechas de publicación verificadas.
- [ ] Crear una confirmación inicial en GitHub Desktop; revisar todos los
      archivos agregados antes de sincronizar. Publicar inicialmente en privado.
- [ ] No describir el software como sistema diagnóstico clínicamente validado.

- [ ] Verificar que los scripts de entrenamiento reciban variables de entorno `DERMAPP_DERM12345_DIR` y `DERMAPP_PNG128_DIR`.
