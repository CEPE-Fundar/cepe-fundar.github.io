/**
 * Red de Expertos nadIA: control de solicitudes del formulario "Ser parte".
 *
 * Va pegado en la planilla "Event Feedback (Respuestas)":
 *   Extensiones → Apps Script → pegar este archivo → Guardar → ejecutar `instalar` una vez.
 *
 * Qué hace:
 *   - Cada respuesta nueva del formulario entra con Estado = "Pendiente".
 *   - Todos los lunes a la mañana manda un mail a la cuenta que lo instaló con las
 *     solicitudes pendientes de validar y las aprobadas que faltan publicar.
 *     Si no hay nada que hacer, no manda nada.
 *
 * Estados (columna "Estado"): Pendiente → Aprobado | Rechazado → Publicado.
 * "Publicado" lo pone la skill /altas-red del repo cuando sube las tarjetas.
 */

const HOJA = 'Respuestas de formulario 1';
const DIA_AVISO = ScriptApp.WeekDay.MONDAY;
const HORA_AVISO = 9; // hora local de la planilla

/** Ejecutar una sola vez: crea los disparadores (y borra los viejos de este script). */
function instalar() {
  ScriptApp.getProjectTriggers().forEach(t => ScriptApp.deleteTrigger(t));
  const planilla = SpreadsheetApp.getActive();
  ScriptApp.newTrigger('alRecibirRespuesta').forSpreadsheet(planilla).onFormSubmit().create();
  ScriptApp.newTrigger('avisoSemanal').timeBased().onWeekDay(DIA_AVISO).atHour(HORA_AVISO).create();
  marcarSinEstado_();
  Logger.log('Listo: aviso semanal los lunes a las ' + HORA_AVISO + ' h y respuestas nuevas como "Pendiente".');
}

/** Disparador del formulario: marca la fila nueva como Pendiente. */
function alRecibirRespuesta(e) {
  const hoja = e.range.getSheet();
  const col = columnas_(hoja);
  if (!hoja.getRange(e.range.getRow(), col.estado).getValue()) {
    hoja.getRange(e.range.getRow(), col.estado).setValue('Pendiente');
  }
}

/** Disparador semanal: arma y manda el resumen. También se puede ejecutar a mano para probar. */
function avisoSemanal() {
  marcarSinEstado_();
  const hoja = SpreadsheetApp.getActive().getSheetByName(HOJA);
  const col = columnas_(hoja);
  const filas = hoja.getDataRange().getValues().slice(1);

  const pendientes = [];
  const aprobadas = [];
  filas.forEach((f, i) => {
    const estado = f[col.estado - 1];
    const persona = {
      fila: i + 2,
      fecha: f[col.fecha - 1],
      nombre: f[col.nombre - 1],
      filiacion: f[col.filiacion - 1],
      ubicacion: f[col.ubicacion - 1],
      area: f[col.area - 1],
      link: f[col.link - 1],
    };
    if (estado === 'Pendiente') pendientes.push(persona);
    if (estado === 'Aprobado') aprobadas.push(persona);
  });

  if (!pendientes.length && !aprobadas.length) return;

  const url = SpreadsheetApp.getActive().getUrl() + '#gid=' + hoja.getSheetId();
  const esc = s => String(s || '').replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
  const fecha = d => d instanceof Date ? Utilities.formatDate(d, Session.getScriptTimeZone(), 'd/M/yyyy') : esc(d);

  let html = '<div style="font-family:Arial,sans-serif;font-size:14px;color:#1a1a1a">';
  if (pendientes.length) {
    html += '<h2 style="color:#2E27F3;font-size:18px">Solicitudes para validar (' + pendientes.length + ')</h2>';
    html += pendientes.map(p =>
      '<div style="margin:0 0 14px;padding:10px 14px;border-left:3px solid #2E27F3;background:#f7f7fb">' +
      '<b>' + esc(p.nombre) + '</b> · ' + esc(p.filiacion) + '<br>' +
      '<span style="color:#555">' + esc(p.ubicacion) + ' · recibida el ' + fecha(p.fecha) + ' · fila ' + p.fila + '</span><br>' +
      esc(p.area) +
      (p.link ? '<br><a href="' + esc(p.link) + '">' + esc(p.link) + '</a>' : '') +
      '</div>').join('');
  }
  if (aprobadas.length) {
    html += '<h2 style="color:#3f6b17;font-size:18px">Aprobadas sin publicar (' + aprobadas.length + ')</h2><p>' +
      aprobadas.map(p => esc(p.nombre)).join(', ') +
      '</p><p>Para publicarlas, corré <code>/altas-red</code> en Claude Code dentro del repo del sitio.</p>';
  }
  html += '<p><a href="' + url + '" style="display:inline-block;padding:8px 18px;border-radius:999px;background:#2E27F3;color:#fff;text-decoration:none">Abrir la planilla</a></p>' +
    '<p style="color:#555">En la columna <b>Estado</b> elegí Aprobado o Rechazado, y en <b>Diáspora</b> Sí o No.</p></div>';

  const asunto = 'Red de Expertos nadIA: ' +
    (pendientes.length ? pendientes.length + ' solicitud' + (pendientes.length > 1 ? 'es' : '') + ' para validar' : '') +
    (pendientes.length && aprobadas.length ? ' · ' : '') +
    (aprobadas.length ? aprobadas.length + ' para publicar' : '');

  MailApp.sendEmail({ to: Session.getEffectiveUser().getEmail(), subject: asunto, htmlBody: html });
}

/** Filas con nombre y sin Estado (p. ej. si el disparador del formulario falló) → Pendiente. */
function marcarSinEstado_() {
  const hoja = SpreadsheetApp.getActive().getSheetByName(HOJA);
  const col = columnas_(hoja);
  const n = hoja.getLastRow() - 1;
  if (n < 1) return;
  const nombres = hoja.getRange(2, col.nombre, n, 1).getValues();
  const rango = hoja.getRange(2, col.estado, n, 1);
  const estados = rango.getValues();
  let cambios = false;
  estados.forEach((e, i) => {
    if (!e[0] && String(nombres[i][0]).trim()) { e[0] = 'Pendiente'; cambios = true; }
  });
  if (cambios) rango.setValues(estados);
}

/** Ubica las columnas por el texto del encabezado (no por posición: el formulario puede sumar preguntas). */
function columnas_(hoja) {
  const enc = hoja.getRange(1, 1, 1, hoja.getLastColumn()).getValues()[0]
    .map(t => String(t).trim().toLowerCase());
  const buscar = inicio => {
    const i = enc.findIndex(t => t.startsWith(inicio));
    if (i < 0) throw new Error('No encuentro la columna "' + inicio + '" en ' + HOJA);
    return i + 1;
  };
  return {
    fecha: buscar('marca temporal'),
    nombre: buscar('nombre completo'),
    filiacion: buscar('filiación'),
    ubicacion: buscar('ubicación'),
    area: buscar('área de especialización'),
    link: buscar('url/link'),
    estado: buscar('estado'),
  };
}
