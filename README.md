# Socios Comerciales — Bomberos Voluntarios de San Carlos

Sistema de administración de socios comerciales escrito en **COBOL para DOS**
entre 1995 y 2001, para el **Cuerpo de Bomberos Voluntarios de San Carlos**,
provincia de Santa Fe, Argentina.

Los comercios de la zona sostenían al cuartel con una cuota mensual según
categoría. Este sistema llevaba el padrón, las categorías y sus importes, y
emitía mes a mes los recibos de cobranza.

## Créditos

### Todo el sistema fue escrito por **Vanina Chalita**, entre 1995 y 2001.

Su firma está en el código: la línea 60 de `MENUS/MENU.CBL` imprime
`" Vanina F.Chalita "` en el ángulo inferior derecho del menú principal. Aparecía
en pantalla cada vez que alguien usaba el sistema.

> #### Este repositorio existe para que no se pierda en el tiempo.

---

## Datos generales

| | |
|---|---|
| **Lenguaje** | COBOL (RM/COBOL-85) |
| **Compilador / runtime** | RM/COBOL-85 versión 4.10I-8086, para DOS |
| **Plataforma** | MS-DOS, terminal de texto 80×24 |
| **Base de datos** | Archivos indexados propios de RM/COBOL |
| **Programas** | 16 |
| **Copybooks** | 2 |
| **Primer fuente** | 9 de septiembre de 1995 |
| **Último cambio** | 23 de octubre de 2001 |
| **Directorio original** | `C:\COMERCIO` |
| **Clave de acceso** | `317495` (en `CLAVE.CBL`) |

El grueso del sistema se escribió entre septiembre y noviembre de 1995. En
octubre de 2001 hubo una segunda tanda que tocó las altas, modificaciones y
listados de comercios.

---

## Qué hace

`MENU.BAT` entra a `C:\COMERCIO` y lanza `RUNCOBOL CLAVE`. Superada la clave,
`CLAVE.CBL` llama a `MENU.CBL`:

```
MENU PRINCIPAL  (muestra la fecha del sistema y la firma de la autora)
├─ 1) Comercios ............ MENU1
│    ├─ Altas / Bajas / Modificaciones
│    └─ Listados ........... LISTASOC → numérico | alfabético
├─ 2) Categorías ........... MENU2
│    └─ Altas / Bajas / Modificaciones de planes y cuotas
├─ 3) Emisión de Recibos ... MENU3
└─ 4) Sistema Operativo
```

Cada opción hace `CALL` + `CANCEL` al programa correspondiente: el patrón de
overlay clásico de DOS para no agotar la memoria convencional.

### Módulos

**Padrón de comercios** — alta con numeración automática (recorre el archivo
hasta encontrar el primer número libre), baja y modificación. La modificación
usa `ACCEPT ... UPDATE`, que presenta el valor actual editable en pantalla en
lugar de obligar a retipearlo.

**Categorías y cuotas** — cada comercio pertenece a una categoría (1 a 4), y
cada categoría tiene un importe mensual. Cambiar la cuota de todo un segmento es
editar un solo registro.

**Emisión de recibos** — `RECIBOS/MENU3.CBL` es el programa central. Pide mes,
año y rango de números de socio, y emite los recibos en formulario continuo, **de
a dos por hoja**: original y duplicado, uno para el cobrador y otro para el
comercio. Cierra con un resumen de totales por categoría, total general de
socios e importe total a cobrar en el mes.

**Listados** — el padrón por número o por orden alfabético, con fecha, hora y
paginación.

---

## Estructura del repositorio

Los fuentes estaban todos sueltos en un único directorio. Acá están agrupados
por función, clasificados según **qué archivo de datos abre cada programa** (sus
`COPY`), no según el nombre.

```
socios-comercio/
├─ ABMC/              Altas, Bajas, Modificaciones — una carpeta por entidad
│  ├─ COMERCIOS/      ALTASOC · BAJASOC · MODISOC
│  └─ CATEGORIAS/     ALTAPLAN · BAJAPLAN · MODIPLAN
├─ MENUS/             CLAVE · MENU · MENU1 · MENU2 · LISTASOC
├─ RECIBOS/           MENU3 — emisión de recibos de cuota
├─ LISTADOS/          LISTSOCN (numérico) · LISTSOCA (alfabético)
├─ COPYBOOKS/         L0000001 · L0000002
├─ CREACION/          CREASOC · CREAPLAN — inicializan los archivos vacíos
├─ OBJ/               objetos .COB ya compilados
├─ DATOS/             archivos de producción (excluidos, ver abajo)
├─ RM/                compilador y runtime (ver "Cómo compilarlo")
├─ HTML/              simulador de la interfaz original
└─ MENU.BAT           lanzador del sistema
```

---

## Modelo de datos

Dos archivos indexados, dos copybooks. El modelo entero entra en once líneas.

| Copybook | Archivo | Registro |
|---|---|---|
| `L0000001` | `A0000001.DAT` | **Socios** — `NRO 9(4)`, `NOMB X(30)`, `DOM X(25)`, `LOC X(20)`, `CAT 99` |
| `L0000002` | `A0000002.DAT` | **Planes** — `NRO-P 99`, `PLAN-P 99`, `IMP-P 9(4)V99` |

El archivo de socios se abre con clave primaria `NRO` y dos claves alternas con
duplicados: `NOMB` (para el listado alfabético) y `CAT` (para recorrer por
categoría al emitir recibos). Es un uso correcto y económico de archivos
indexados: tres formas de recorrer el mismo archivo sin duplicar datos.

---

## Los archivos de datos

`DATOS/` está excluido del repositorio, y es la decisión más importante acá.

`A0000001.DAT` es el **padrón real de socios** al 19 de noviembre de 2001: razón
social, domicilio, localidad y categoría de cada comercio adherido. Son datos de
personas y comercios identificables de una localidad chica. No se publica.

`A0000002.DAT` es la tabla de categorías y cuotas — sin datos personales, pero
es un archivo indexado binario ilegible sin el runtime, así que tampoco aporta
nada publicarlo.

Los programas de `CREACION/` generan ambos archivos vacíos desde cero, que es lo
que necesitás para levantar el sistema sin los datos originales.

---

## Cómo correrlo hoy

Los `.EXE` son binarios de 16 bits: Windows moderno no los ejecuta nativamente.
Hace falta **DOSBox** o similar.

El compilador y el runtime (`RMCOBOL.EXE`, `RUNCOBOL.EXE`, `RMCOBOL.OVY`,
`ASK.EXE`, `LK.COM`) están excluidos por `.gitignore`: RM/COBOL es software
comercial con licencia (Ryan-McFarland → Liant → Micro Focus → Rocket Software),
no abandonware. `RM/CO.BAT` y `MENU.BAT`, que son propios del sistema, sí están.

### Cómo compilarlo

`CO.BAT` compila con `rmcobol %1` y los fuentes hacen `COPY "L0000001"` sin ruta,
o sea que el compilador espera los copybooks **en el directorio actual**. Esta
estructura de carpetas es para leer y navegar el código; para compilar hay que
aplanar el árbol en un directorio temporal con los `.CBL` y los copybooks todos
juntos, como estaban originalmente.

---

## Simulador de la interfaz

`HTML/socios-comercio-ui.html` reconstruye la interfaz original en el navegador,
en un solo archivo sin dependencias. No es una maqueta: es un emulador de
terminal 80×24 por celdas que implementa las mismas primitivas que usa el COBOL
(`DISPLAY LINE/POSITION`, `ACCEPT ... PROMPT ECHO`, `CONTROL "UPPER"`, los
atributos `REVERSE` y `LOW`, y el `POSITION 0` que continúa donde terminó el
display anterior).

**Los 16 programas están simulados**, incluida la emisión de recibos completa con
sus dos comprobantes por hoja y el resumen de totales. Los socios son de muestra.

---

## Notas sobre el código

Es COBOL procedural de los noventa: párrafos numerados, `GO TO` como control de
flujo principal, `GO ... DEPENDING ON` para los menús, y la interfaz dibujada con
`DISPLAY ... LINE n POSITION m` sobre 80×24, con caracteres de bloque CP437 para
los recuadros. El marco de pantalla es de tres capas anidadas (80, 78 y 76
columnas), que le da un aspecto bastante más cuidado que el típico de la época.

Algunas cosas para tener en cuenta:

- **`LISTSOCN.CBL` imprime el encabezado equivocado.** Dice *"Socios del Servicio
  de Ambulancia"*, porque el programa se copió del sistema hermano de socios de
  ambulancia y nunca se corrigió el literal. Es el listado numérico de
  *comercios*. `LISTSOCA.CBL`, reescrito en 2001, sí dice "Socios Comerciales".
- **`ALTASOC.CBL` declara `PROGRAM-ID. ALTSOC`.** El `CALL` funciona igual porque
  RM/COBOL resuelve por nombre de archivo objeto, no por `PROGRAM-ID`.
- **Inconsistencia de validación en `ALTASOC.CBL`.** La rutina de alta acepta
  categorías `1 OR 2 OR 3 OR 4`, pero la de modificación acepta sólo
  `1 OR 2 OR 3`. Un comercio dado de alta en categoría 4 no puede editarse sin
  cambiarle la categoría.
- **`ALTASOC.CBL` tiene dos párrafos numerados `51.`** Compila porque ninguno se
  referencia con `GO`, pero es un descuido.
- **Codificación CP437.** Los fuentes no son UTF-8. Las eñes, los acentos y el
  carácter de relleno `░` (byte `0xB0`) se ven mal en visores que asumen UTF-8,
  incluida la vista de GitHub. Los bytes se conservan tal cual a propósito.

Del lado bueno, hay cosas que en el sistema hermano de facturación todavía no
aparecían y acá ya están: `ACCEPT ... UPDATE` para editar sin retipear,
`CONTROL "UPPER"` para normalizar la entrada, `ACCEPT FROM DATE` para tomar la
fecha del sistema, textos de interfaz en mayúscula y minúscula en lugar de todo
en mayúsculas, y `START ... KEY NOT <` para posicionarse en el rango de socios a
liquidar en lugar de recorrer el archivo entero. Es código de 1995 que se nota
posterior y más maduro.
