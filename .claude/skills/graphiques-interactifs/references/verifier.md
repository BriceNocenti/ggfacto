# Vérifier un widget sans écran

Chromium est installé (`/usr/bin/chromium`). Trois gestes, du plus simple au plus fin.

## 1. Un widget seul, enregistré

Une page entière (un livre, un pilote de 10 Mo) se capture mal : le défilement vers un graphique
ne se fait pas sans interface. Enregistrer le widget seul :

```r
w <- ggfacto(acm, data, sup_vars = c(AGE, DIPLOME), interactive = TRUE)
htmlwidgets::saveWidget(w, f <- "/chemin/w.html", selfcontained = TRUE)
```

## 2. Simuler un survol

ggiraph pose la classe `hover_data_<id du svg>` sur tous les éléments de l'id survolé : la poser
soi-même par un script ajouté à la fin de la page, après un délai (le widget se dessine d'abord).

```r
js <- "<script>setTimeout(function(){
  var svg = document.querySelector('svg');
  svg.querySelectorAll('[data-id=\"2\"]').forEach(function(e){
    e.classList.add('hover_data_' + svg.id)});
}, 2000);</script></body>"
x <- readLines(f); writeLines(sub("</body>", js, x, fixed = TRUE), f)
```

puis

```bash
chromium --headless --no-sandbox --disable-gpu --hide-scrollbars --virtual-time-budget=4000 \
  --window-size=700,600 --screenshot=out.png file:///chemin/w.html
```

## 3. Lire le style calculé et les animations

Le script écrit ce qu'il mesure dans un `<pre id="dbg">`, que `--dump-dom` rend :

```js
var t = svg.querySelector('text.hover_data_' + svg.id), c = getComputedStyle(t);
out = 'stroke=' + c.stroke + ' anim=' + c.animationName + ' n=' + t.getAnimations().length;
```

```bash
chromium --headless --no-sandbox --disable-gpu --virtual-time-budget=4000 --dump-dom \
  file:///chemin/w.html | grep -o '<pre id="dbg">[^<]*'
```

- `--force-prefers-reduced-motion` : vérifier le comportement sous « réduire les animations ».
- `matchMedia('(prefers-reduced-motion: reduce)').matches` : ce que voit le navigateur.
- ⚠ Le temps virtuel ne fait pas avancer les animations CSS : une capture est un instant fixe,
  `getAnimations()` dit qu'elles tournent, le maintainer juge le mouvement.

## Une bulle, en image

Les bulles ne se capturent pas au survol : composer une page qui les affiche côte à côte, dans
un `div.tooltip_X` portant le style de la bulle (`css_tooltip` de `girafe_widget()`) et la feuille
du widget (le `<style>` que `tooltip_ink()` met dans le svg, sa classe ramenée à `tooltip_X`), les
`\n` changés en `<br/>`.
