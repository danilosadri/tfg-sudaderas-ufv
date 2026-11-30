# TFG · Preferencias de compra en moda casual masculina joven (UFV)

Datos, código y documentación del anteproyecto del Trabajo Fin de Grado de **Daniel González Sadri** (Grado en Business Analytics, Universidad Francisco de Vitoria, curso 2026-27).

**Título:** Análisis de las preferencias de compra y oportunidades competitivas en el mercado español de moda casual masculina joven mediante experimentos de elección discreta y segmentación de consumidores.

## Contenido

| Carpeta | Qué contiene |
|---|---|
| `1_Fuentes_secundarias` | INE (gasto en vestido y calzado; hombres de 18 a 30 años por comunidad autónoma), The Hype List de Modaes y Google Trends (tres descargas, su promedio y controles). |
| `2_Auditoria_piloto` | Auditoría piloto de 26 sudaderas de seis marcas, manual de codificación, doble codificación ciega y kappa. |
| `3_Encuesta_y_diseno` | Borrador del cuestionario, diseño experimental (idefix), ilustraciones de ejemplo de las tareas de elección, traducción inversa de las escalas y comprobación de la marca ficticia. |
| `4_Scripts` | Scripts de R para promediar las descargas de Google Trends y calcular el kappa. |

La descripción de cada archivo, su procedencia y sus limitaciones está en **[LEEME.txt](LEEME.txt)**.

## Cómo reproducir los cálculos

Hace falta R 4.4; el diseño experimental necesita además el paquete `idefix` (versión 1.1.0).

- **Promedio de Google Trends:** desde `1_Fuentes_secundarias`, ejecutar `Rscript ../4_Scripts/Promediar_descargas_GoogleTrends.R`.
- **Kappa de la doble codificación:** desde `4_Scripts`, ejecutar `Rscript Kappa_doble_codificacion.R`.
- **Diseño experimental:** desde `3_Encuesta_y_diseno`, ejecutar `Rscript Diseno_experimental_idefix.R` (semilla 20261118).

Los CSV están en UTF-8 con BOM, con separador «;» y coma decimal, y se abren directamente en Excel en español.

## Estado

Anteproyecto (entrega en Canvas: 4 de diciembre de 2026). Todavía no incluye las respuestas de la encuesta (trabajo de campo en enero y febrero de 2027) ni la auditoría definitiva de los catálogos (enero y marzo de 2027).

## Fuentes y uso de IA

Los datos secundarios proceden de fuentes públicas (INE, Modaes y Google Trends), citadas en `LEEME.txt`. Parte del trabajo se hizo con asistencia de IA (Claude Opus 5.5, de Anthropic): el apartado 6 de `LEEME.txt` enumera qué partes, y la memoria incluye la declaración de uso de IA según la taxonomía CRediT. Las decisiones y la responsabilidad académica corresponden al autor.
