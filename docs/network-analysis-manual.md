# Psychological Network Analysis: manual

EGAnetLab 1.1.0 · **EGAnet Lab › Network Analysis › Psychological Network Analysis**

[Versión en español](#análisis-de-redes-psicológicas-manual)

This manual walks through the analysis with the example data that ship with
the module: 11 depressive symptoms of the CES-D answered by 515 older adults
(Fried et al., 2015). Every number below is the output of EGAnetLab 1.1.0
with the options shown. The figures are drawn by the module's own plot
functions; in jamovi they look the same, with jamovi's theme.

## Contents

1. [What the analysis does](#1-what-the-analysis-does)
2. [Data](#2-data)
3. [Worked example: a network of depressive symptoms](#3-worked-example-a-network-of-depressive-symptoms)
4. [Centrality and bridge centrality](#4-centrality-and-bridge-centrality)
5. [Accuracy and stability](#5-accuracy-and-stability)
6. [Comparing two groups: the Network Comparison Test](#6-comparing-two-groups-the-network-comparison-test)
7. [Writing it up](#7-writing-it-up)
8. [Options at a glance](#8-options-at-a-glance)
9. [Notices and what to do about them](#9-notices-and-what-to-do-about-them)
10. [References](#10-references)

---

## 1. What the analysis does

A psychological network treats each variable (a symptom, an attitude, an
item) as a node and draws an edge between two nodes when they are related
**after the other variables are held constant**. Each edge is a partial
correlation. EGAnetLab estimates the network as a Gaussian graphical model
with the graphical lasso and EBIC model selection (Epskamp & Fried, 2018;
Friedman et al., 2008; Foygel & Drton, 2010): small partial correlations
are set to exactly zero, so the network keeps only the edges the data
support.

The analysis then answers four questions, in this order:

| Question | Section of the output |
|---|---|
| Which variables are connected, how strongly, and with what sign? | Estimated network |
| Which variables hold a central position, or connect groups of variables? | Centrality |
| Are the edges precise, and is the order of centrality stable enough to read? | Accuracy and stability |
| Do the networks of two groups, or of two measurements, differ? | Network Comparison Test |

**What it does not do.** Edges in cross-sectional data are associations,
not causes, and a central variable is not shown to be a good target for
intervention. The report says so wherever it matters.

**EGA or network analysis?** Exploratory Graph Analysis (the EGA analysis
of this module) uses the same network to ask *how many dimensions* a scale
has. The Psychological Network Analysis is for a set of variables you want
to study as a system, item by item, such as the symptoms of one or more
disorders.

## 2. Data

- **Variables.** Continuous or ordinal (Likert) variables. With the
  automatic correlation, ordinal variables use polychoric correlations and
  binary variables tetrachoric ones. Binary variables get a notice: a
  Gaussian network is only an approximation for them.
- **Missing values.** Pairwise (default: each correlation uses every case
  with both values) or listwise (only complete cases). The summary table
  says how many cases were used.
- **Sample size.** No hard limit, but networks need many cases. With fewer
  than about 10 cases per variable a notice warns that the edges and their
  order will be uncertain; the stability analysis shows how much.
- **Grouping variable** (optional, for the Network Comparison Test): a
  variable with two or more groups of at least 10 cases. **Second
  measurement** (optional): the same variables measured again in the same
  people, for a paired comparison.

## 3. Worked example: a network of depressive symptoms

Open **⋮ › Open › Data Library › EGAnet Lab › Depressive symptoms, CES-D
(n=515)**. The 11 columns are the CES-D symptoms:

| Column | Symptom | Column | Symptom |
|---|---|---|---|
| `depr` | Felt depressed | `enjoy` | Enjoyed life (positively worded) |
| `effort` | Everything was an effort | `appet` | Did not feel like eating |
| `sleep` | Sleep was restless | `sad` | Felt sad |
| `happy` | Was happy (positively worded) | `dislike` | Felt people disliked me |
| `lonely` | Felt lonely | `getgo` | Could not get going |
| `unfr` | People were unfriendly | | |

**Steps.**

1. Open **EGAnet Lab › Network Analysis › Psychological Network Analysis**.
2. Move the 11 symptoms to **Variables**. The network, the centrality table
   and the report appear at once with the defaults (automatic correlation,
   pairwise missing values, EBIC gamma 0.50).
3. Under **Bridge centrality**, below *Centrality of each variable* at the
   top, choose **Declared node groups**. This enables the **Node Groups**
   box.
4. In **Node Groups**, add four groups and drag the symptoms into them:
   *Depressed affect* (`depr`, `lonely`, `sad`), *Positive affect*
   (`happy`, `enjoy`), *Somatic* (`effort`, `sleep`, `appet`, `getgo`) and
   *Interpersonal* (`unfr`, `dislike`). These are the four classic CES-D
   factors.
5. Tick **Accuracy and stability (bootstrap)** at the top. Leave 1000 samples of each
   kind and seed 2026. With 11 variables and 515 cases this takes about a
   minute.

**The network.**

| Nodes | Cases | Edges | Possible edges | Density | Global strength | Mean absolute weight |
|---|---|---|---|---|---|---|
| 11 | 515 | 36 | 55 | 0.65 | 4.62 | 0.13 |

![Network of 11 CES-D symptoms colored by declared group](manual/cesd-network.png)

Green edges are positive and red edges negative; the thicker the edge, the
stronger the partial correlation. The five strongest edges join symptoms of
the same group: `unfr`–`dislike` (0.49), `happy`–`enjoy` (0.49),
`lonely`–`sad` (0.45), `effort`–`getgo` (0.42) and `depr`–`sad` (0.39). The
edge table lists every edge with its group relation ("Within Somatic",
"Between Positive affect and Depressed affect"), from strongest to weakest.

The network has 8 negative edges, all between a positively worded item
(`happy`, `enjoy`) and the rest, for example `happy`–`lonely` (−0.18).
They are expected: being happy more often goes with feeling lonely less
often. The interpretation flags negative edges and asks you to check
whether one of the items is reverse worded; here that is the explanation,
and the items are kept as they are.

## 4. Centrality and bridge centrality

The centrality table gives, for each symptom:

- **Strength**: the sum of the absolute weights of its edges.
- **Expected influence**: the same sum keeping the sign, so negative edges
  subtract (Robinaugh et al., 2016). It is the better index when the
  network has negative edges, as here.
- **Expected influence (2 steps)**: adds the edges of its neighbors,
  weighted by the edge that reaches them.
- **Bridge strength** and **bridge expected influence**: the same sums
  counting only the edges to symptoms of *other* groups (Jones et al.,
  2021). They point to the symptoms that connect groups.

Values are standardized across variables by default (mean 0, SD 1); untick
**Centrality › Standardized values (z)** for raw sums.

![Centrality profile of the 11 symptoms](manual/cesd-centrality.png)

`sad` has the highest strength (z = 2.39) and the highest expected
influence (z = 1.65). `happy` and `enjoy` have average strength but the
lowest expected influence (z = −1.62 and −1.49), because their edges are
negative. By bridge strength, `depr` (z = 1.50) and `sad` (1.16) connect
the depressed-affect group with the rest.

> **Read centrality only together with its stability.** Without
> Accuracy and stability, the interpretation names the most central
> variables but reminds you that their order has not been checked. With
> it, the interpretation uses the CS coefficient to say whether the order
> can be read (next section).

## 5. Accuracy and stability

Two bootstraps, both run in blocks of 100 samples so jamovi can stop or
restart between blocks (Epskamp et al., 2018):

- **Resampling cases** (with replacement) gives a 95% interval for every
  edge and, optionally, difference tests between edges and between
  centralities.
- **Dropping cases** (estimating the network on smaller and smaller
  subsamples) gives the **CS coefficient**: the largest proportion of cases
  that can be dropped while the order of centrality still correlates .70 or
  more with the original in 95% of the samples. Below .25 the order should
  not be interpreted; .50 or more is preferred.

| Measure | CS | Reading |
|---|---|---|
| Strength | 0.36 | Interpret with care (.25 to .50) |
| Expected influence | 0.52 | Stable (.50 or more) |
| Expected influence (2 steps) | 0.67 | Stable (.50 or more) |
| Bridge strength | 0.21 | Not interpretable (below .25) |
| Bridge expected influence | 0.52 | Stable (.50 or more) |

![Correlation with the original order as cases are dropped](manual/cesd-case-drop.png)

What this means for the example:

- The order by **expected influence** is stable: `sad`, `dislike` and
  `effort` lead it, and that conclusion would survive losing half of the
  sample.
- The order by **strength** is only moderately stable: `sad` stands out, but
  small differences between the other symptoms should not be read.
- The order by **bridge strength** is not interpretable (CS = 0.21): do not
  report `depr` as "the bridge symptom". Bridge expected influence, in
  contrast, is stable.
- **Edges.** The strongest edges are estimated in practically every sample
  (`happy`–`enjoy` and `lonely`–`sad` in 100%), but 27 of the 36 edges
  have an interval that includes zero, so many weak edges may be absent in
  another sample. The mean interval width is 0.20.
- **Difference tests** (optional): by strength, 14 of 55 pairs of symptoms
  differ. The tests are not corrected for multiple comparisons, so they are
  exploratory, and they are only meaningful for a measure whose CS is .25
  or more.

The same seed with the same data and options reproduces the same numbers.

## 6. Comparing two groups: the Network Comparison Test

The CES-D example has no grouping variable, so this section uses the Big
Five data (**Big Five personality items (n=2800)**) with the five
neuroticism items `N1`–`N5` and `gender` as grouping variable.

1. Move `N1`–`N5` to **Variables** and `gender` to **Grouping Variable**.
2. Tick **Network Comparison Test (NCT)** at the top. In the **Network
   Comparison Test** box, tick **Test every edge** and **Test strength and
   expected influence**; leave 1000 permutations, Holm
   correction and seed 2026. This takes under a minute.

The NCT estimates the network of each group, then shuffles people between
the groups many times to see how large the differences would be by chance
(van Borkulo et al., 2023). It uses complete cases: here 889 men and 1805
women.

| Test | Male | Female | Statistic | p |
|---|---|---|---|---|
| Network structure (M) | | | 0.100 | .072 |
| Global strength (S) | 1.78 | 1.83 | 0.046 | .293 |

Neither test is significant, no single edge differs after the Holm
correction, and no item differs in strength or expected influence. The
interpretation adds the key caveat: a non-significant NCT does not show
that the networks are equal. Tick **Network of each group** to draw the
two networks with a common layout, so they can be compared edge by edge.

**Choices in this box.** *Correlations (NCT)*: Pearson (fast) or the same as the
main network (with polychoric correlations, recomputed in every
permutation, much slower). *Second measurement*: for the same people
measured twice, move the second set of variables to **Same Variables,
Second Measurement**, in the same order; the NCT then permutes within persons.

## 7. Writing it up

The **Report** at the end gives a methods paragraph ready to adapt. For the
CES-D example:

> A regularized partial correlation network (Gaussian graphical model) was
> estimated for 11 variables (n = 515) with the graphical lasso and EBIC
> model selection (gamma = 0.50; Epskamp & Fried, 2018), on Pearson and
> polychoric correlations with pairwise handling of missing values, using
> EGAnetLab 1.1.0 in jamovi. The network had 36 of 55 possible edges
> (density = 0.65). Accuracy was assessed with 1000 bootstrap samples
> resampling cases and 1000 samples dropping cases (seed 2026; Epskamp et
> al., 2018). Centrality stability: strength = 0.36, expected influence =
> 0.52, expected influence (2 steps) = 0.67, bridge strength = 0.21, bridge
> expected influence = 0.52. Edges are partial associations in
> cross-sectional data and do not indicate causal direction.

Below it, the **analysis record** lists the versions of R and of every
package used, and the equivalent R code, so a reviewer can reproduce each
number. Cite the packages and the references that jamovi lists under each
table.

## 8. Options at a glance

| Box | Option | Default | When to change it |
|---|---|---|---|
| Top of the panel | Bridge centrality | None | Declared node groups (theory-based; enables Node Groups) or Detected (Walktrap, as in EGA) |
| Variables | Node Groups | none | To declare groups of variables (for example, symptoms of two disorders) for bridge centrality |
| Estimation | Correlation | Automatic | Pearson for continuous data and speed; Spearman for skewed continuous data |
| Estimation | Missing values | Pairwise | Listwise when cases with missing values differ systematically and enough complete cases remain |
| Estimation | EBIC gamma | 0.50 | 0.25 keeps more weak edges (moderate samples, exploratory aims); 0 (BIC) gives the densest network |
| Centrality | Standardized values (z) | On | Off to report raw sums |
| Accuracy and Stability | Samples resampling / dropping cases | 1000 / 1000 | More for publication-grade CS near the .25 / .50 cut-offs; fewer only to try the analysis |
| Accuracy and Stability | Difference tests | Off | On to test which variables or edges differ (exploratory) |
| Network Comparison Test | Permutations | 1000 | More when a p value is close to the threshold |
| Network Comparison Test | Test every edge / Test strength and expected influence | Off | On to locate where two networks differ |
| Network Comparison Test | p-value correction | Holm | Another method if your field requires it |
| Report Content | Key findings summary, About your choices, Table of edges, Report paragraph and record | On | Off to shorten the output |
| Report Content | Help texts (section introductions, how to read each table, "Next step" sentences) | Off | On while learning the method or teaching it |
| Network Plot | Layout, nodes, edges, labels, legend | Module defaults | Same controls as the EGA plot |

## 9. Notices and what to do about them

| Notice | What to do |
|---|---|
| Variables with only two values | Read the network as approximate; an Ising model is the dedicated model for binary data |
| Fewer than about 10 cases per variable | Run Accuracy and stability before reading centrality; consider fewer variables |
| Bridge centrality needs at least two groups | Declare a second group or choose Detected |
| Variables in a node group but not in Variables | Add them to Variables, or remove them from the group |
| Variables not placed in any declared group | They form the group "Not assigned"; place them if they belong to a declared group |
| No groups to compare (NCT) | Add a grouping variable with two groups of 10 or more cases, or a second measurement |
| A constant variable, or one with fewer than two observed values | The analysis stops and names it: remove it from Variables |

## 10. References

- Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating psychological networks and their accuracy: A tutorial paper. *Behavior Research Methods, 50*(1), 195–212. https://doi.org/10.3758/s13428-017-0862-1
- Epskamp, S., & Fried, E. I. (2018). A tutorial on regularized partial correlation networks. *Psychological Methods, 23*(4), 617–634. https://doi.org/10.1037/met0000167
- Foygel, R., & Drton, M. (2010). Extended Bayesian information criteria for Gaussian graphical models. *Advances in Neural Information Processing Systems, 23*, 604–612.
- Fried, E. I., Bockting, C., Arjadi, R., Borsboom, D., Amshoff, M., Cramer, A. O. J., Epskamp, S., Tuerlinckx, F., Carr, D., & Stroebe, M. (2015). From loss to loneliness: The relationship between bereavement and depressive symptoms. *Journal of Abnormal Psychology, 124*(2), 256–265. https://doi.org/10.1037/abn0000028
- Friedman, J., Hastie, T., & Tibshirani, R. (2008). Sparse inverse covariance estimation with the graphical lasso. *Biostatistics, 9*(3), 432–441. https://doi.org/10.1093/biostatistics/kxm045
- Jones, P. J., Ma, R., & McNally, R. J. (2021). Bridge centrality: A network approach to understanding comorbidity. *Multivariate Behavioral Research, 56*(2), 353–367. https://doi.org/10.1080/00273171.2019.1614898
- Robinaugh, D. J., Millner, A. J., & McNally, R. J. (2016). Identifying highly influential nodes in the complicated grief network. *Journal of Abnormal Psychology, 125*(6), 747–757. https://doi.org/10.1037/abn0000181
- van Borkulo, C. D., van Bork, R., Boschloo, L., Kossakowski, J. J., Tio, P., Schoevers, R. A., Borsboom, D., & Waldorp, L. J. (2023). Comparing network structures on three aspects: A permutation test. *Psychological Methods, 28*(6), 1273–1285. https://doi.org/10.1037/met0000476

---

# Análisis de redes psicológicas: manual

EGAnetLab 1.1.0 · **EGAnet Lab › Network Analysis › Psychological Network Analysis**

Este manual recorre el análisis con los datos de ejemplo que trae el
módulo: 11 síntomas depresivos de la CES-D respondidos por 515 adultos
mayores (Fried et al., 2015). Cada número es la salida de EGAnetLab 1.1.0
con las opciones indicadas. Las figuras las dibujan las propias funciones
gráficas del módulo; en jamovi se ven igual, con el tema de jamovi. Las
referencias completas están en la sección 10 de la versión en inglés.

## 1. Qué hace el análisis

Una red psicológica trata cada variable (un síntoma, una actitud, un ítem)
como un nodo y traza una arista entre dos nodos cuando se relacionan
**una vez que el resto de las variables se mantiene constante**. Cada
arista es una correlación parcial. EGAnetLab estima la red como un modelo
gráfico gaussiano con el lazo gráfico y selección por EBIC (Epskamp y
Fried, 2018; Friedman et al., 2008; Foygel y Drton, 2010): las
correlaciones parciales pequeñas pasan a ser exactamente cero, así que la
red conserva solo las aristas que los datos respaldan.

Después responde cuatro preguntas, en este orden: qué variables se
conectan, con qué fuerza y signo (Red estimada); qué variables ocupan una
posición central o conectan grupos (Centralidad); si las aristas son
precisas y el orden de centralidad es lo bastante estable para leerlo
(Precisión y estabilidad); y si las redes de dos grupos, o de dos
mediciones, difieren (Network Comparison Test).

**Lo que no hace.** Las aristas en datos transversales son asociaciones, no
causas, y una variable central no queda demostrada como buen blanco de
intervención. El informe lo dice donde importa.

**¿EGA o análisis de redes?** El Análisis Exploratorio de Grafos (el
análisis EGA del módulo) usa la misma red para preguntar *cuántas
dimensiones* tiene una escala. El Análisis de redes psicológicas es para un
conjunto de variables que se quiere estudiar como sistema, variable a
variable, como los síntomas de uno o más trastornos.

## 2. Datos

- **Variables.** Continuas u ordinales (Likert). Con la correlación
  automática, las ordinales usan correlaciones policóricas y las binarias
  tetracóricas. Las binarias reciben un aviso: para ellas una red gaussiana
  es solo una aproximación.
- **Valores perdidos.** Por pares (por defecto) o por lista. La tabla de
  resumen dice cuántos casos se usaron.
- **Tamaño de muestra.** Sin límite fijo, pero las redes necesitan muchos
  casos. Con menos de unos 10 casos por variable un aviso advierte que las
  aristas y su orden serán inciertos; el análisis de estabilidad muestra
  cuánto.
- **Variable de agrupación** (opcional, para el NCT): dos o más grupos de al
  menos 10 casos. **Segunda medición** (opcional): las mismas variables
  medidas otra vez en las mismas personas, para una comparación pareada.

## 3. Ejemplo: una red de síntomas depresivos

Abra **⋮ › Abrir › Biblioteca de datos › EGAnet Lab › Depressive symptoms,
CES-D (n=515)**. Las columnas son los síntomas de la CES-D: `depr` (se
sintió deprimido), `effort` (todo le costaba esfuerzo), `sleep` (sueño
inquieto), `happy` (estuvo feliz, en positivo), `lonely` (se sintió solo),
`unfr` (la gente fue poco amable), `enjoy` (disfrutó de la vida, en
positivo), `appet` (no tenía ganas de comer), `sad` (se sintió triste),
`dislike` (sintió que no le querían) y `getgo` (no conseguía ponerse en
marcha).

**Pasos.**

1. Abra **EGAnet Lab › Network Analysis › Psychological Network Analysis**.
2. Pase los 11 síntomas a **Variables**. La red, la tabla de centralidad y
   el informe aparecen enseguida con los valores por defecto (correlación
   automática, perdidos por pares, gamma del EBIC 0.50).
3. En **Bridge centrality**, debajo de *Centrality of each variable* en la
   parte superior, elija **Declared node groups**. Así se activa la caja
   **Node Groups**.
4. En **Node Groups**, añada cuatro grupos y arrastre los síntomas:
   *Depressed affect* (`depr`, `lonely`, `sad`), *Positive affect*
   (`happy`, `enjoy`), *Somatic* (`effort`, `sleep`, `appet`, `getgo`) e
   *Interpersonal* (`unfr`, `dislike`), los cuatro factores clásicos de la
   CES-D.
5. Marque **Accuracy and stability (bootstrap)** arriba. Deje 1000 muestras de cada
   tipo y la semilla 2026. Con 11 variables y 515 casos tarda alrededor de
   un minuto.

**La red.** Tiene 36 de 55 aristas posibles (densidad 0.65) y una fuerza
global de 4.62 (figura `manual/cesd-network.png` de arriba). Las cinco
aristas más fuertes unen síntomas del mismo grupo: `unfr`–`dislike` (0.49),
`happy`–`enjoy` (0.49), `lonely`–`sad` (0.45), `effort`–`getgo` (0.42) y
`depr`–`sad` (0.39). Las 8 aristas negativas unen un ítem redactado en
positivo (`happy`, `enjoy`) con el resto, por ejemplo `happy`–`lonely`
(−0.18): estar feliz más a menudo va con sentirse solo menos a menudo. La
interpretación señala las aristas negativas y pide comprobar si algún ítem
está redactado en sentido inverso; aquí esa es la explicación y los ítems
se dejan como están.

## 4. Centralidad y centralidad puente

Para cada síntoma, la tabla da la **fuerza** (suma de los pesos absolutos
de sus aristas), la **influencia esperada** (la misma suma con signo, así
que las aristas negativas restan; es el mejor índice cuando hay aristas
negativas, como aquí), la **influencia esperada de 2 pasos** (añade las
aristas de sus vecinas) y la **fuerza puente** y la **influencia esperada
puente** (solo las aristas hacia síntomas de *otros* grupos). Los valores
se estandarizan por defecto.

`sad` tiene la mayor fuerza (z = 2.39) y la mayor influencia esperada
(z = 1.65). `happy` y `enjoy` tienen una fuerza media pero la menor
influencia esperada (z = −1.62 y −1.49), porque sus aristas son negativas.
Por fuerza puente, `depr` (z = 1.50) y `sad` (1.16) conectan el afecto
depresivo con el resto.

> **Lea la centralidad solo junto con su estabilidad.** Sin Precisión y
> estabilidad, la interpretación nombra las variables más centrales pero
> recuerda que su orden no se ha comprobado. Con ella, usa el coeficiente
> CS para decir si el orden puede leerse.

## 5. Precisión y estabilidad

Dos bootstraps, ambos en bloques de 100 muestras para que jamovi pueda
detenerse o reiniciar entre bloques: el **remuestreo de casos** da un
intervalo del 95% para cada arista y, si se piden, pruebas de diferencias;
la **eliminación de casos** da el **coeficiente CS**, la mayor proporción
de casos que se puede eliminar sin que el orden de centralidad deje de
correlacionar .70 o más con el original en el 95% de las muestras. Por
debajo de .25 el orden no se interpreta; se prefiere .50 o más.

En el ejemplo: fuerza 0.36 (interpretar con cuidado), influencia esperada
0.52 (estable), influencia esperada de 2 pasos 0.67 (estable), fuerza
puente 0.21 (no interpretable) e influencia esperada puente 0.52 (estable).
Por tanto:

- El orden por **influencia esperada** es estable: lo encabezan `sad`,
  `dislike` y `effort`, y esa conclusión resistiría perder la mitad de la
  muestra.
- Por **fuerza**, `sad` destaca, pero no deben leerse las diferencias
  pequeñas entre los demás síntomas.
- La **fuerza puente** no es interpretable: no informe de `depr` como «el
  síntoma puente». La influencia esperada puente, en cambio, es estable.
- **Aristas.** Las más fuertes aparecen prácticamente en todas las
  muestras, pero 27 de las 36 tienen un intervalo que incluye el cero, así
  que muchas aristas débiles podrían no aparecer en otra muestra.
- **Pruebas de diferencias** (opcionales): por fuerza, 14 de 55 pares
  difieren. No se corrigen por comparaciones múltiples, así que son
  exploratorias.

La misma semilla con los mismos datos y opciones reproduce los mismos
números.

## 6. Comparar dos grupos: el Network Comparison Test

Los datos de la CES-D no tienen variable de agrupación, así que este
apartado usa los Cinco Grandes (**Big Five personality items (n=2800)**)
con los ítems de neuroticismo `N1`–`N5` y `gender` como variable de
agrupación. Marque **Network Comparison Test (NCT)** arriba, y en la caja
**Network Comparison Test** marque **Test every edge** y **Test strength
and expected influence**, con 1000 permutaciones, corrección de Holm y
semilla 2026 (menos de un minuto). El NCT usa casos completos: 889 hombres
y 1805 mujeres.

La estructura de la red (M = 0.100, p = .072) y la fuerza global (1.78
frente a 1.83, p = .293) no difieren; ninguna arista ni ningún ítem difiere
tras la corrección. La interpretación añade la advertencia clave: un NCT no
significativo no demuestra que las redes sean iguales. Marque **Network of
each group** para dibujar las dos redes con la misma disposición y
compararlas arista a arista. Para las
mismas personas medidas dos veces, pase la segunda medición a **Same
Variables, Second Measurement**, en el mismo orden.

## 7. Cómo informarlo

El **Informe** del final da un párrafo de método listo para adaptar (en
español si jamovi está en español), y el **registro del análisis** lista
las versiones de R y de cada paquete y el código R equivalente, para que un
revisor pueda reproducir cada número. Cite las referencias que jamovi pone
bajo cada tabla.

## 8. Opciones y avisos

La tabla de opciones y la de avisos de las secciones 8 y 9 de la versión en
inglés valen tal cual: los nombres de las opciones son los que muestra
jamovi.
