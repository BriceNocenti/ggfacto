---
name: graphiques-interactifs
description: Travailler les graphiques interactifs de ggfacto (ggiraph) et les plans cliquables des exercices de formations_stat (click_plan) — le survol (ce qui s'allume, pulse, se souligne), les infobulles en tableau, la feuille de style d'un widget, les animations CSS, l'accessibilité, et la vérification dans un navigateur sans interface. Utiliser dès qu'il s'agit de modifier ce qui se passe au survol d'un graphique ggfacto, d'une infobulle (tooltip), d'un widget girafe, de la CSS de ggiraph (opts_hover, girafe_css, hover_css), d'une animation ou d'une pulsation, d'un halo ou d'un soulignement de texte SVG, de prefers-reduced-motion, des cibles d'un plan cliquable (webex.css, tx-survol), ou de vérifier un widget avec Chromium headless — même sans nommer ggiraph.
---

# Les graphiques interactifs de ggfacto

Un graphique ggfacto est d'abord un ggplot ; `ggi()` (`R/render.R`) en fait un widget girafe, et
**tout ce qui touche au survol se règle à trois endroits, et seulement là** :

1. la CSS de survol de ggiraph — `hover_css()` (`R/render.R`), passée à `opts_hover()` par
   `girafe_widget()`, plus la CSS propre d'une couche (`hover_css =` d'une geom interactive) ;
2. le SVG du widget, réécrit après `girafe()` — `reveal_on_hover()`, `tooltip_ink()`,
   `pulse_on_hover()` y ajoutent chacun un `<style>` (global : chaque règle est préfixée par l'id
   du svg ou la classe `tooltip_<id>`) ;
3. un script lancé une fois le widget mis en page — `htmlwidgets::onRender(widget, underline_js())`,
   pour ce qui demande la page dessinée (mesurer un texte, `getBBox()`).

Le reste — les données des bulles, leurs tableaux — se fabrique en R, dans le modèle du graphique
(`R/tooltips.R`), avant le rendu.

## Ce que fait un survol aujourd'hui, et pourquoi

| élément survolé | effet | où |
| --- | --- | --- |
| point, trait, contour de boîte, flèche, croix du point central | or `#e6ae02`, **pulse** (opacité du contour 1 → 0,3, 0,6 s) | `hover_css()`, `hover_pulse()` |
| trait d'une variable ordonnée | idem, élargi à 1,8 px | `hover_css(line =)` dans `ordered_paths()` |
| boîte d'une classe | idem, bordure 2,5 px ; la boîte reste au repos | `hover_css(area =)` |
| texte | or plus foncé `#ce9c03`, gras, halo blanc, **soulignement qui pulse** ; le texte ne pulse jamais | `hover_css()`, `pulse_on_hover()`, `underline_js()` |
| flèche d'ACP | ses projections apparaissent et pulsent ; la boîte d'une coordonnée est claire `#fff8e1`, bordure or | `reveal_on_hover()` |

- **Un id de survol par variable** (`data_id`) : survoler une modalité allume toute sa variable, son
  trait ordinal et ses points. C'est un choix de lecture (garder), pas une limite. Un point du
  nuage a son propre id hors classes, et l'id de sa classe sinon : le survoler allume sa classe.
  (Un id commun à tout le nuage a été essayé puis retiré : le bouton « Profils » fait ce travail.)
- **Chaque couche porte son rôle dans son id** (`ggr-<role>-<id>`, `role_id()`), que `role_tags()`
  sépare dans le SVG en `data-id` nu et `data-ggrole` (`profiles`, `active`, `sup`, `clust`). Un
  graphique imprimé sans `ggi()` (un `dsvg` comme `click_plan()`) garde le préfixe : le retirer.
- **Les couleurs** ont été choisies par le maintainer à l'écran (`#976c00`, puis `#c19101`, trop
  sombres ou ternes, ont été écartés) : ne pas les recalculer, les demander.
- **La durée** : 0,6 s, choisie à l'essai (0,9 s est la valeur « classique » ; en dessous de 0,6 s,
  c'est nerveux ; le seuil WCAG des clignotements est de 3 par seconde).

## Les pièges de ggiraph (tous mesurés)

- **La règle générique de `girafe_css()` touche tous les éléments.** Un `fill` dedans a peint l'aire
  sous une polyligne ouverte et le fond d'une boîte d'étiquette (le texte disparaissait). Seul un
  point (`circle`) reçoit un `fill`. Types : `text` ; `point` = circle ; `line` = line, polyline ;
  `area` = rect, polygon, path. Une boîte d'étiquette (ggrepel) est un `polygon` ; une pointe de
  flèche, une `polyline` ; la croix `shape = 3`, deux `line`.
- **La CSS propre d'une couche (`hover_css =`) est rattachée à l'id, pas à la couche** : elle
  s'applique aux étiquettes de la variable aussi. Toujours passer le jeu typé complet
  (`hover_css(line = "stroke-width:1.8px;")`) : une règle non typée a cerné le texte d'or épais.
- **ggiraph donne `pointer-events: all` à tout élément qui a un id** : une polyligne ouverte
  attrapait le pointeur dans toute l'aire entre ses points et masquait ce qui est dessous. Remède :
  `pointer-events: visibleStroke` sur `line[data-id]`, `polyline[data-id]` (`tooltip_ink()`).
- **Un élément sans id ne capte pas le pointeur** ; un élément montré au survol d'un autre (les
  projections) porte `data-reveal`, et une règle `:has()` par id le montre :
  `#svg:has([data-id='X'].hover_data_svg) [data-reveal='X']`.
- **Les sauts de ligne d'une bulle** : ggiraph ne change `\n` en `<br/>` que si le texte ne commence
  ET ne finit pas par une balise. `ggiraph_text()` les fait tous lui-même ; jamais de `\n` dans un
  `<table>` (le parseur repousserait le `<br/>` au-dessus).
- **La bulle** est un `div.tooltip_<id du svg>` ajouté à la page : la page hôte (bootstrap,
  Quarto) y impose ses règles sur `b`, `table`, `td` ; les annuler dans le `<style>` du widget.
- **Le poids** : chaque bulle est portée par chaque élément de son id (boîte ET texte), en attribut
  `title` ; un tableau omet ses balises de fin (`<tr><td>a<td>b`), ce que le html permet.

## Les boutons qui masquent un rôle

`toggles_js()` (`R/render.R`) ajoute notre propre barre, en haut à gauche du panneau : un bouton par
rôle dessiné, aucun pour un seul (`ggi(toggles = FALSE)` l'enlève). Un clic pose la classe
`ggoff-<role>` sur le svg, et une règle par rôle (`role_tags()`) masque ses éléments. L'aspect
(`toggles_css()`, une feuille ajoutée une fois à la page) est celui des cibles de `webex.css` :
montré = or comme une cible choisie, masqué = bleu `#2c5d8f` en pointillés, contour qui pulse au
survol ; la feuille entre dans une chaîne JavaScript entre apostrophes : aucun guillemet dedans.
- **Le plein écran de ggiraph déplace le svg** dans une fenêtre ajoutée au `body` (ce n'est pas
  l'API Fullscreen). Un `MutationObserver` sur la boîte d'origine fait suivre la barre, et sa
  place se lit en pixels par `svg.getScreenCTM()` (la fenêtre centre le svg avec des marges).
- **`display:none`, jamais `visibility`** : ggiraph donne `pointer-events: all` à tout élément qui a
  un id, qui attrape le pointeur à travers `visibility:hidden` — un élément caché s'allumerait et
  montrerait sa bulle.
- **Hors de la barre de ggiraph**, dont les internes changent d'une version à l'autre.
- **Dans la boîte du svg, pas dans celle du widget** : une page enregistrée sans `fill_page()` a une
  boîte de widget plus basse que le svg, et un bouton « en bas » tombait au milieu du graphique.
  Sa place est lue sur le rectangle de découpe du panneau, en pourcentage, pour suivre le
  redimensionnement ; en haut à gauche de la page, elle couvrait le titre de l'axe 2.
- ⚠ **Les segments de ggrepel n'ont pas d'id** (ggiraph ne donne ses attributs qu'au texte et à la
  boîte d'une étiquette), et ggrepel dessine TOUS les segments d'une couche avant ses étiquettes :
  un segment n'est pas à côté de son étiquette. Le script rattache chaque trait plein de la suite de
  traits sans id qui précède les étiquettes à l'étiquette de sa couleur que touche son extrémité
  côté étiquette (celle sans pointe) ; sa pointe (la polyligne qui suit) avec lui ; les axes,
  pointillés, jamais.
- ⚠ **Mesurer un texte (`getBBox()`) après `document.fonts.ready`** : la police du widget est
  embarquée et se charge après le premier rendu ; mesurée dans la police de secours, une étiquette
  de l'ACM de sven17 manquait son segment de quelques pixels. Le soulignement attend aussi. Vérifié sur une ACM avec et sans classes, avec ellipses, une AC, une ACP : ne restent sans
  rôle que les axes et le cadre du cercle d'ACP.
- La sonde : compter `[data-ggrole=…]` par rôle, les `line`/`polyline` sans rôle ni id, puis cliquer
  un bouton et lire `getComputedStyle(e).display` et `document.elementFromPoint()` au centre d'une
  étiquette masquée.

## L'interrupteur des bulles (survol / clic)

Dans la même fonction (`toggles_js()`), au bout de la barre des filtres, séparé par un espace plus
large : un bouton rond, une bulle dessinée en SVG (pas d'émoji), évidée au clic, pleine sur fond
bleu au survol ; son `title` dit le mode et ce que fait un clic. **Le clic est le mode par défaut**
(`ggi(tooltips =)`, `options(ggfacto.tooltips =)`), posé au chargement par le script, qui tourne
même sans barre (`toggles = FALSE`). Au mode clic, une classe sur le
`body` (`ggtip-click-<id du svg>`) cache la bulle de ggiraph par `visibility` (son fondu joue sur
l'opacité, qu'on ne touche pas) ; un clic sur un élément ajoute `ggtip-open-<id>`, retirée dès que
le pointeur quitte l'élément. La seule prise sur ggiraph est la classe `tooltip_<id du svg>`.
- ⚠ **ggiraph efface sa bulle au `pointerdown`** (le début de tout clic) : au mode clic, un écouteur
  en capture sur le `document` arrête le `pointerdown` destiné au graphique.
- ⚠ **Vérifier avec de vrais événements de souris** : un `MouseEvent` simulé par script n'atteint
  pas les écouteurs de ggiraph (pointer events). `puppeteer-core` sur `/usr/bin/chromium`
  (`npm install puppeteer-core` dans le scratchpad), `page.mouse.move()` / `click()`, puis l'état
  de la bulle (`visibility`, `opacity`) échantillonné toutes les 100 ms.

## Un contour nul : ggiraph ne l'écrit pas

Le périphérique de ggiraph n'écrit aucun `stroke-width` pour un contour de 0 (mesuré : il l'écrit à
1), et le SVG vaut alors 1 : les points d'une classe (`stroke = 0`) prenaient un contour que l'image
(svglite, `stroke-width: 0.00`) n'a pas, plus vifs. `zero_strokes()` rend le 0 ; la css de survol
d'un point lui donne `stroke-width:1px`, sans quoi il ne pulserait plus.

## Les animations CSS (tous mesurés)

- **Une déclaration `!important` l'emporte sur une animation** : la propriété animée ne doit jamais
  l'être (un « halo pulsé » restait blanc). Gagner par la spécificité (`#id du svg`).
- **Une animation d'opacité posée hors de la règle qui révèle** un élément caché l'emporte sur l'état
  caché : il pulse au repos. L'animation va DANS la règle `:has()` qui le montre.
- **`prefers-reduced-motion: reduce`** est vrai dès que Windows a ses « effets d'animation »
  désactivés (le cas du maintainer) : couper la pulsation la cachait à toute personne dans ce cas.
  Elle y est **ralentie** (double période, `--ggpulse: 1.2s`), pas arrêtée : une
  pulsation d'opacité ne déplace rien, et c'est le mouvement que vise la préférence.
- **Une seule période, une variable CSS** (`--ggpulse`, posée sur le svg) que toutes les animations
  lisent : la préférence « réduire les animations » ne change qu'elle. Une durée réglée élément par
  élément a désynchronisé l'ACP — la règle de ralentissement visait les éléments survolés et
  oubliait les projections révélées, qui pulsaient deux fois plus vite que leur flèche.
- **Une animation part quand sa règle s'applique** : posée dans la règle de survol, elle démarre au
  survol, en phase avec les autres. Une animation qui tourne cachée depuis le chargement n'a pas
  été vue pulser chez le maintainer.
- **Faire pulser le texte : non** (un texte à lire reste stable). Pour le mettre en évidence sans
  place prise : un halo (`paint-order: stroke; stroke: #fff`), qui le détache aussi d'un trait ; un
  soulignement dessiné par script. Écartés : un cadre (`geom_label` déplace ggrepel et ses cadres
  se chevauchent), `text-decoration` (peu fiable sur un texte SVG), un halo qui pulse vers l'or
  autour de lettres or (invisible).

## Vérifier sans écran

Voir `references/verifier.md` : capture Chromium sans interface, survol simulé (poser la classe
`hover_data_<id>` par script), style calculé et animations lues par `--dump-dom`, préférence forcée.
⚠ Une capture fixe ne montre pas une animation : la vérifier par `getAnimations()`, et faire juger
le mouvement à l'écran par le maintainer (page de diagnostic dans `~/Documents/`).

## Les plans cliquables des exercices (formations_stat)

`click_plan()` (`~/github/formations_stat/R/setup.R`) imprime le ggplot en SVG simple (`dsvg`),
**sans ggiraph** : pas de CSS de survol ggiraph, pas de bulles. Les cibles (`.webex-cell
.tx-cible`), leurs relais (`.tx-relais`, l'étiquette, la flèche) et leurs états vivent dans
`webex.css` / `webex.js`, dont la source est `~/github/webexercises/inst/reports/default/` :
modifier là, puis `Rscript dev/sync_extension.R` (webexercises) et `bash dev/sync_extensions.sh`
(formations_stat) — quatre copies, un test échoue sinon.
- La cible d'une flèche d'ACP est un trait épais invisible posé dessus (`.tx-cible.tx-aide`), sans
  anneau ; la flèche, relais, porte les états.
- Pulsation : **au survol seulement** (la cible et ses relais, `tx-survol`) ; une cible choisie reste
  or, fixe ; plus rien ne pulse après « Soumettre » (`.webex-check:not(.unchecked)`), même si un
  pointeur y était posé (les événements sont gelés, la classe resterait).
