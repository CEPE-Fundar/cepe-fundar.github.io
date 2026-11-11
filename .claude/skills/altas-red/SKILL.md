---
name: altas-red
description: Publica en nadia.ar las tarjetas de la Red de Expertos aprobadas en la planilla del formulario "Ser parte" (Estado = Aprobado). Usar cuando el usuario pida procesar altas, publicar aprobados o actualizar las tarjetas de Redes.
---

# Altas de la Red de Expertos

La planilla de respuestas es la fuente de verdad del estado de cada solicitud.

- Planilla: "Event Feedback (Respuestas)", id `1kPYXNgWmNflqTq7tHyaRwO6Cvo_OOrSkT2T3Agv5Elk`, hoja `Respuestas de formulario 1`.
- Columnas: A Marca temporal · B Nombre · C Filiación · D Ubicación · E Área de especialización · F Foto (archivo, link de Drive) · G Foto (URL) · H Links · I Correo · J Teléfono · K **Estado** · L **Diáspora**. Antes de leer, verificá los encabezados: si el formulario sumó preguntas, las columnas pueden haberse corrido.
- Estado: `Pendiente` → `Aprobado` | `Rechazado` → `Publicado`. Solo se procesan las filas `Aprobado`.
- El aviso semanal por mail lo manda `scripts/apps-script/aviso_semanal.gs` (instalado en la planilla). Esta skill no lo toca.

## Reglas que no se negocian

- **El nombre es el que la persona cargó en el formulario.** No corregir tildes, mayúsculas ni nada.
- **Nunca publicar correo ni teléfono** (columnas I y J). No copiarlos al yml ni a ningún archivo del repo.
- **Diáspora: la fuente de verdad es la pestaña `Diáspora 2026`** de la misma planilla. Tiene las columnas Nombre · Grupo de trabajo (Innovación / Gobernanza / Adopción / Educación) · Rol · En la Red nadIA (Sí/No).
  - Para cada aprobado, buscarlo en esa pestaña sin tildes ni mayúsculas, por nombre y apellido.
  - Si figura: poner `origen: "Red de la Diáspora 2026"`, completar la columna L de Respuestas con `Sí` y, al publicar, poner `En la Red nadIA = Sí` en la pestaña.
  - Si tiene grupo de trabajo, esa área va **siempre** primera en `categories`.
  - Si no figura, es `No`. Si la coincidencia es dudosa (apellido igual, nombre distinto), preguntarle al usuario. Nunca suponer.
  - Si la columna L ya dice algo distinto de lo que da la pestaña, avisarle al usuario.
- En textos visibles no usar la palabra "catálogo". Tono sobrio.
- No commitear ni subir sin el OK explícito del usuario.

## Pasos

0. **Grupos de trabajo al día.** Leer la pestaña `Diáspora 2026` y comparar con `redes/expertos.yml`. A cada persona ya publicada que tenga grupo asignado y no lo lleve en `categories`, sumárselo primero. Avisar estos cambios junto con las altas.

1. **Leer** la hoja (A:L) con el conector de Google Sheets. Listar las filas `Aprobado` y descartar las que ya estén en `redes/expertos.yml` (mismo nombre). Si no hay ninguna, avisar y terminar. Mostrar también cuántas siguen `Pendiente`.

2. **Armar las entradas** al final de `redes/expertos.yml`, siguiendo el formato del encabezado del archivo:
   - `nombre`, `filiacion`, `ubicacion`: tal cual el formulario. Solo se recortan espacios.
   - `region`: `Argentina` o `Exterior` según la ubicación.
   - `origen: "Red de la Diáspora 2026"` solo si Diáspora = Sí.
   - `especialidad`: el texto del formulario, apenas limpiado (espacios, puntuación final).
   - `categories`: primero el grupo de trabajo de la Diáspora, si tiene. Después, de 1 a 3 áreas de la lista cerrada del encabezado del yml, elegidas según la especialidad. Si ninguna encaja, proponer al usuario sumar un área nueva antes de inventarla.
   - `links`: uno por URL de la columna H, con texto `Web`, `LinkedIn`, `GitHub`, `Google Scholar`, etc. según el dominio.
   - `foto: ""` por ahora.

3. **Fotos.**
   - Si hay archivo (columna F, link de Drive `open?id=…`), bajarlo con el conector de Drive a una carpeta nueva del scratchpad, con el nombre `foto - <Nombre tal como está en el yml>.<ext>`. Después correr `python scripts/fotos_expertos.py <carpeta>`.
   - Si solo hay URL (columna G), correr `python scripts/fotos_expertos.py --url "<Nombre>=<URL>"`.
   - Mirar cada foto resultante en `redes/fotos/`. Si el recorte centrado corta la cara, volver a recortar a mano alrededor de la cara (400x400, sin EXIF).
   - Si no hay foto, se dejan las iniciales.

4. **Chequear.**
   - `python scripts/check_datos_personales.py` tiene que pasar.
   - `quarto render` desde la raíz del repo.
   - Vista previa: `python -m http.server 8765 --directory docs`, lanzado desde la raíz, nunca con cwd dentro de `docs/`. Revisar `redes/integrantes.html` en escritorio y en celular.
   - Mostrarle al usuario las tarjetas nuevas y esperar su OK.

5. **Publicar** (con OK):
   - Commit con mensaje del estilo "Suma a X, Y y Z a la Red de Expertos" y push a `main`.
   - En la planilla, pasar esas filas a `Publicado` en la columna K.
   - Frenar el servidor de vista previa.
