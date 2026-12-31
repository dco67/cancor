source("global.R")

# ============================================================================
# UI — CANCOR
# ============================================================================
ui <- page_sidebar(
  useShinyjs(),
  title    = "Analyse Canonique des Corrélations (CANCOR)",
  theme    = bs_theme(bootswatch = "flatly"),
  fillable = FALSE,

  # ── Sidebar ──────────────────────────────────────────────────────────────
  sidebar = sidebar(width = 310, bg = "#f8f9fa",

    tags$h6("Source de données", style="font-weight:bold;"),
    radioButtons("source_donnees", NULL,
      choices  = c("Simulées"       = "sim",
                   "Exemple réel"   = "reel",
                   "Cas prédéfini"  = "predefini",
                   "Tableau RxC"    = "tableau"),
      selected = "sim"),
    
    conditionalPanel("input.source_donnees == 'tableau'",
      tags$h6("Dimensions du tableau", style="font-weight:bold;"),
      fluidRow(
        column(6, numericInput("tab_R", "R (lignes)",
                               min=2, max=8, value=3, step=1)),
        column(6, numericInput("tab_C", "C (colonnes)",
                               min=2, max=8, value=3, step=1))
      ),
      
  textInput("tab_rownames", "Noms des lignes (séparés par ,)",
            value="L1,L2,L3"),
  textInput("tab_colnames", "Noms des colonnes (séparés par ,)",
            value="C1,C2,C3")
),

    conditionalPanel("input.source_donnees == 'predefini'",
      selectInput("cas_predefini", "Cas particulier",
        choices = c(
          "Pearson (p=1, q=1, continues)"             = "pearson",
          "Régression multiple (p=3, q=1, continues)" = "regression",
          "Point-bisériale (p=1, q=1 dich.)"          = "point_biserial",
          "Logistique (p=3, q=1 dich.)"               = "logistique",
          "AFD / MANOVA (p=4, q=groupes)"             = "afd",
          "Correspondances (dummy × dummy)"            = "correspondances",
          "CANCOR général (p=3, q=3, continues)"      = "cancor"))
    ),

    conditionalPanel("input.source_donnees == 'reel'",
selectInput("exemple_reel", "Jeu de données",
  choices = c(
    "Rohwer — aptitudes & rendement (n=37)"      = "rohwer",
    "LifeCycleSavings — économie (n=50)"          = "lifecycle",
    "USArrests — criminalité (n=50)"              = "usarrests",
    "PASEC — rendement scolaire Haïti (n=200)"   = "pasec_haiti",
    "DHS — santé & socioéconomique Haïti (n=300)"= "dhs_haiti")),
hr()
    ),

    conditionalPanel("input.source_donnees == 'sim'",
      tags$h6("Structure", style="font-weight:bold;"),
      fluidRow(
        column(4, numericInput("N",   "N",      min=10,  max=1000, value=100, step=10)),
        column(4, numericInput("p",   "p (X)",  min=1,   max=6,    value=3,   step=1)),
        column(4, numericInput("q",   "q (Y)",  min=1,   max=6,    value=3,   step=1))
      ),

      tags$h6("Type de variables", style="font-weight:bold;"),
      fluidRow(
        column(6,
          tags$small("Ensemble X", style="font-weight:bold;"),
          selectInput("type_x", NULL,
            choices  = c("Continues"="continue","Dichotomiques"="dichotomique",
                         "Dummy (k cat)"="dummy","Dummy groupe"="dummy_groupe"),
            selected = "continue")),
        column(6,
          tags$small("Ensemble Y", style="font-weight:bold;"),
          selectInput("type_y", NULL,
            choices  = c("Continues"="continue","Dichotomiques"="dichotomique",
                         "Dummy (k cat)"="dummy","Dummy groupe"="dummy_groupe"),
            selected = "continue"))
      ),

      conditionalPanel(
        "input.type_x=='dummy'||input.type_x=='dummy_groupe'||
         input.type_y=='dummy'||input.type_y=='dummy_groupe'",
        fluidRow(
          column(6, conditionalPanel(
            "input.type_x=='dummy'||input.type_x=='dummy_groupe'",
            numericInput("k_x","k catég. X", min=2, max=6, value=3, step=1))),
          column(6, conditionalPanel(
            "input.type_y=='dummy'||input.type_y=='dummy_groupe'",
            numericInput("k_y","k catég. Y", min=2, max=6, value=3, step=1)))
        )
      ),

      hr(),
      tags$h6("Corrélations canoniques théoriques", style="font-weight:bold;"),
      uiOutput("sliders_rc"),
      hr(),

      tags$h6("Corrélations intra-ensembles", style="font-weight:bold;"),
      fluidRow(
        column(6,
          tags$small("Rxx", style="font-weight:bold;"),
          sliderInput("rxx", NULL, min=0, max=.8, value=.4, step=.1)),
        column(6,
          tags$small("Ryy", style="font-weight:bold;"),
          sliderInput("ryy", NULL, min=0, max=.8, value=.4, step=.1))
      ),
      hr(),
    ), # fin sim

conditionalPanel(
  "input.source_donnees == 'sim'",
  hr(),
  actionButton("resample", "🔄 Nouvel échantillon",
               class="btn-primary btn-sm w-100"),
  numericInput("seed", "Graine",
               value=as.integer(Sys.time()) %% 9999,
               min=1, max=9999),
  hr()
),
    
    uiOutput("cas_detecte_ui"),
hr(),
tags$div(
  style="text-align:center; font-size:0.85rem; padding:8px;",
  tags$a(
    href="https://dcstats.org/cancor",
    target="_blank",
    icon("book-open"),
    strong(" Manuel pédagogique")
  ),
  tags$br(),
  tags$span(style="color:gray; font-size:0.75rem;",
            "Théorie, exemples et exercices")
)
  ),

  # ── Onglets principaux ────────────────────────────────────────────────────
  navset_tab(
    id = "nav_principal",

    # ════════════════════════════════════════════════════════════════════════
    # 1. INTRODUCTION
    # ════════════════════════════════════════════════════════════════════════
    nav_panel("📚 Introduction",
      navset_tab(

nav_panel("🗺️ Démarrage", br(),
          div(class="alert alert-info p-2 mb-3",
  style="font-size:0.9rem;",
  icon("book-open"),
  strong(" Manuel pédagogique disponible : "),
  tags$a("dcstats.org/cancor",
         href="https://dcstats.org/cancor",
         target="_blank"),
  " — théorie complète, exemples commentés et exercices."
),
  fluidRow(column(12, card(
    style="border-left:4px solid #4C72B0;",
    card_header("Guide de démarrage"),
    card_body(HTML("
<div class='row'>
<div class='col-md-6'>
<h5>📋 Structure de l'application</h5>
<ol style='line-height:2.4;'>
  <li><strong>📚 Introduction</strong> — Contexte, théorie, cas particuliers, séquence.</li>
  <li><strong>📋 Données</strong> — Source, matrices de corrélation, export.</li>
  <li><strong>📈 Analyse</strong> — Corrélations, fonctions, structure, redondance, graphiques.</li>
  <li><strong>🔄 Comparaison</strong> — CANCOR vs méthode classique (cas prédéfinis).</li>
  <li><strong>💻 Syntaxe</strong> — R et Stata.</li>
  <li><strong>📄 Rapport</strong> — Export HTML ou Word.</li>
</ol>

<h5>🎛️ Barre latérale</h5>
<ul style='line-height:2.0;'>
  <li><strong>Source</strong> — Simulées / Exemple réel / Cas prédéfini / Tableau RxC</li>
  <li><strong>N, p, q</strong> — taille et nombre de variables</li>
  <li><strong>Type X/Y</strong> — continues, dichotomiques, dummy</li>
  <li><strong>Rc₁, Rc₂...</strong> — corrélations canoniques théoriques (données simulées)</li>
  <li><strong>Rxx, Ryy</strong> — corrélations intra-ensemble</li>
  <li><strong>Cas détecté</strong> — méthode identifiée automatiquement</li>
</ul>
<div class='alert alert-info mt-2'>
💡 Les boutons <strong>ℹ️</strong> dans chaque onglet ouvrent
une fenêtre d'aide contextuelle pour interpréter les résultats.
</div>
</div>

<div class='col-md-6'>
<h5>🚀 Par où commencer ?</h5>
<div class='card mb-2' style='border-left:3px solid #55A868;'>
<div class='card-body p-2'>
<strong>Étape 1 — Choisir une source de données</strong><br/>
<small>Dans la barre latérale, sélectionnez :<br/>
- <em>Simulées</em> : contrôle total des paramètres<br/>
- <em>Exemple réel</em> : données Rohwer, LifeCycleSavings, USArrests<br/>
- <em>Cas prédéfini</em> : Pearson, Régression, AFD, etc.<br/>
- <em>Tableau RxC</em> : saisie directe d'un tableau de contingence</small>
</div></div>

<div class='card mb-2' style='border-left:3px solid #4C72B0;'>
<div class='card-body p-2'>
<strong>Étape 2 — Explorer les données</strong><br/>
<small>Onglet <strong>📋 Données</strong> : vérifiez les matrices Rxx, Ryy, Rxy.
Une Rxy avec des valeurs élevées suggère des relations inter-ensembles fortes
— la CANCOR sera informative.</small>
</div></div>

<div class='card mb-2' style='border-left:3px solid #DD8452;'>
<div class='card-body p-2'>
<strong>Étape 3 — Examiner les corrélations canoniques</strong><br/>
<small>Onglet <strong>📈 Analyse → Corrélations</strong> : combien de rc sont
significatives ? Rc₁² indique la proportion de variance partagée sur la
première dimension.</small>
</div></div>

<div class='card mb-2' style='border-left:3px solid #C44E52;'>
<div class='card-body p-2'>
<strong>Étape 4 — Interpréter la structure</strong><br/>
<small>Onglet <strong>Structure canonique</strong> : quelles variables X sont
liées à U₁ ? Quelles variables Y sont liées à V₁ ?
Utilisez la règle de coupure |r| ≥ 0.30.</small>
</div></div>

<div class='card mb-2' style='border-left:3px solid #8172B2;'>
<div class='card-body p-2'>
<strong>Étape 5 — Évaluer la redondance</strong><br/>
<small>Onglet <strong>Redondance</strong> : rc élevé ≠ redondance élevée !
L'indice de Stewart-Love Rd(Y|X) mesure la vraie utilité pratique
de la relation canonique.</small>
</div></div>

<div class='card mb-2' style='border-left:3px solid #937860;'>
<div class='card-body p-2'>
<strong>Étape 6 — Exporter</strong><br/>
<small>Onglet <strong>📄 Rapport</strong> : générez un rapport complet HTML ou Word
avec interprétations automatiques. Onglet <strong>💻 Syntaxe</strong> : récupérez
le code R ou Stata adapté à votre cas.</small>
</div></div>

<div class='alert alert-success mt-2' style='font-size:0.85rem;'>
🎯 <strong>Conseil pour débuter :</strong> Choisissez <em>Cas prédéfini → CANCOR général</em>
avec les paramètres par défaut. Observez comment Rc₁ (forte), Rc₂ (modérée) et Rc₃ (faible)
se manifestent dans tous les onglets — puis consultez l'onglet <strong>Comparaison</strong>
pour voir l'équivalence avec la méthode classique.
</div>
</div>
</div>
    "))
  )))
), # fin Démarrage

nav_panel("💡 Concepts", br(),
  navset_tab(

    # ── 1. L'idée de base ──────────────────────────────────────────────────
    nav_panel("🎯 L'idée de base", br(),
      fluidRow(
        column(6, card(
          card_header("Deux ensembles de variables"),
          withMathJax(), HTML("
<p>La CANCOR part d'une question simple :</p>
<div class='alert alert-primary text-center' style='font-size:1.1rem;'>
  <strong>Dans quelle mesure l'ensemble X est-il lié à l'ensemble Y ?</strong>
</div>
<p>Contrairement à la régression qui prédit <em>une</em> variable Y
à partir de plusieurs X, la CANCOR traite <em>deux ensembles complets</em>
de variables simultanément.</p>

<table class='table table-bordered mt-3'>
<thead class='table-primary'>
<tr><th>Méthode</th><th>Ensemble X</th><th>Ensemble Y</th></tr>
</thead><tbody>
<tr><td>Corrélation</td><td>1 variable</td><td>1 variable</td></tr>
<tr><td>Régression</td><td>p variables</td><td>1 variable</td></tr>
<tr class='table-warning'><td><strong>CANCOR</strong></td>
    <td><strong>p variables</strong></td>
    <td><strong>q variables</strong></td></tr>
</tbody></table>

<p class='mt-3'>La CANCOR résout le problème en cherchant des
<strong>combinaisons linéaires</strong> U et V telles que :</p>
<p>$$\\text{max } r(U, V) = r(a'X, b'Y) = rc_1$$</p>
<p>C'est la <strong>corrélation canonique</strong> — la plus grande
corrélation possible entre une combinaison de X et une combinaison de Y.</p>
          ")
        )),
        column(6, card(
          card_header("Visualisation — deux ensembles liés"),
          plotOutput("plot_concept_base", height="350px")
        ))
      )
    ), # fin L'idée de base

    # ── 2. De la corrélation simple à la CANCOR ────────────────────────────
    nav_panel("📈 De r à Rc", br(),
      fluidRow(column(12, card(
        card_header("Généralisation progressive"),
        HTML("
<div class='row'>
<div class='col-md-3 text-center'>
<div class='card border-primary'>
<div class='card-header bg-primary text-white'>Pearson</div>
<div class='card-body'>
<p style='font-size:2rem;'>r</p>
<p>1 variable X<br/>1 variable Y</p>
<p class='text-muted' style='font-size:0.8rem;'>
cor(X₁, Y₁)</p>
</div></div>
<div style='font-size:2rem;'>↓</div>
</div>

<div class='col-md-3 text-center'>
<div class='card border-success'>
<div class='card-header bg-success text-white'>Régression</div>
<div class='card-body'>
<p style='font-size:2rem;'>R</p>
<p>p variables X<br/>1 variable Y</p>
<p class='text-muted' style='font-size:0.8rem;'>
cor(Xβ, Y₁)</p>
</div></div>
<div style='font-size:2rem;'>↓</div>
</div>

<div class='col-md-3 text-center'>
<div class='card border-warning'>
<div class='card-header bg-warning'>Corrélation multiple</div>
<div class='card-body'>
<p style='font-size:2rem;'>R²</p>
<p>p variables X<br/>q variables Y séparément</p>
<p class='text-muted' style='font-size:0.8rem;'>
q régressions séparées</p>
</div></div>
<div style='font-size:2rem;'>↓</div>
</div>

<div class='col-md-3 text-center'>
<div class='card border-danger'>
<div class='card-header bg-danger text-white'>CANCOR ⭐</div>
<div class='card-body'>
<p style='font-size:2rem;'>rc</p>
<p>p variables X<br/>q variables Y simultanément</p>
<p class='text-muted' style='font-size:0.8rem;'>
cor(a'X, b'Y) maximale</p>
</div></div>
</div>
</div>
        ")
      ))), br(),
      fluidRow(
        column(6, card(
          card_header("Corrélation simple r vs Rc₁"),
          sliderInput("concept_r_rc", "Corrélation théorique Rc₁",
                      min=0, max=0.95, value=0.70, step=0.05),
          plotOutput("plot_concept_r_vs_rc", height="280px")
        )),
        column(6, card(
          card_header("Ce que Rc₁ maximise"),
          withMathJax(), HTML("
<p>Soit X = (X₁, X₂) et Y = (Y₁, Y₂). La CANCOR cherche :</p>
<p>$$U_1 = a_1 X_1 + a_2 X_2$$
$$V_1 = b_1 Y_1 + b_2 Y_2$$</p>
<p>tels que r(U₁, V₁) soit <strong>maximum</strong>.</p>
<hr/>
<p>Parmi toutes les combinaisons possibles de a₁, a₂, b₁, b₂,
la CANCOR trouve la <em>meilleure</em> — celle qui maximise
la corrélation entre les deux ensembles.</p>
<div class='alert alert-info mt-3'>
<strong>Analogie :</strong> C'est comme trouver le meilleur angle
de coupe pour voir la structure commune entre X et Y.
Chaque dimension canonique révèle un aspect différent
de cette structure.
</div>
          ")
        ))
      )
    ), # fin De r à Rc

    # ── 3. Variables canoniques ─────────────────────────────────────────────
    nav_panel("🔄 Variables canoniques", br(),
      fluidRow(
        column(5, card(
          card_header("Construction de U et V"),
          withMathJax(), HTML("
<p>Les <strong>variables canoniques</strong> U et V sont des
<em>résumés pondérés</em> de chaque ensemble :</p>
<p>$$U_1 = a_{11}X_1 + a_{12}X_2 + a_{13}X_3$$
$$V_1 = b_{11}Y_1 + b_{12}Y_2 + b_{13}Y_3$$</p>
<p>Les poids a et b sont choisis pour <strong>maximiser r(U₁, V₁) = Rc₁</strong>.</p>
<hr/>
<h6>Propriétés importantes :</h6>
<ul>
  <li>U₁ et V₁ sont <strong>standardisés</strong> (moyenne=0, variance=1)</li>
  <li>Les paires (U₁,V₁), (U₂,V₂), ... sont <strong>orthogonales</strong>
      entre elles</li>
  <li>Rc₁ ≥ Rc₂ ≥ ... ≥ rcs ≥ 0</li>
  <li>s = min(p,q) paires au maximum</li>
</ul>
<hr/>
<h6>Interprétation des poids :</h6>
<p>Les poids standardisés indiquent la <em>contribution relative</em>
de chaque variable originale à la variable canonique — comme les
coefficients β en régression.</p>
          ")
        )),
        column(7, card(
          card_header("Visualisation interactive"),
          fluidRow(
            column(6, sliderInput("concept_a1", "Poids a₁ (X₁)",
                                  min=-1, max=1, value=0.7, step=0.1)),
            column(6, sliderInput("concept_a2", "Poids a₂ (X₂)",
                                  min=-1, max=1, value=0.5, step=0.1))
          ),
          fluidRow(
            column(6, sliderInput("concept_b1", "Poids b₁ (Y₁)",
                                  min=-1, max=1, value=0.6, step=0.1)),
            column(6, sliderInput("concept_b2", "Poids b₂ (Y₂)",
                                  min=-1, max=1, value=0.8, step=0.1))
          ),
          plotOutput("plot_concept_uv", height="260px"),
          verbatimTextOutput("concept_rc_actuel")
        ))
      )
    ), # fin Variables canoniques

    # ── 4. Dimensions multiples ─────────────────────────────────────────────
    nav_panel("📐 Dimensions multiples", br(),
      fluidRow(column(12, card(
        card_header("Pourquoi plusieurs dimensions ?"),
        HTML("
<div class='row'>
<div class='col-md-6'>
<p>La première dimension canonique (U₁, V₁) capture la
<strong>relation la plus forte</strong> entre X et Y.
Mais il peut exister d'autres relations indépendantes !</p>

<div class='alert alert-primary p-2'>
<strong>Exemple concret :</strong><br/>
X = {aptitude verbale, aptitude numérique, mémoire}<br/>
Y = {note français, note maths, note sciences}<br/><br/>
<strong>Dimension 1</strong> : aptitude générale ↔ rendement général (Rc₁ = 0.85)<br/>
<strong>Dimension 2</strong> : verbal spécifique ↔ français spécifique (Rc₂ = 0.45)<br/>
<strong>Dimension 3</strong> : numérique spécifique ↔ maths spécifique (Rc₃ = 0.20)
</div>

<p class='mt-3'>Chaque dimension révèle un aspect <em>différent</em>
et <em>indépendant</em> de la relation entre X et Y.</p>
</div>
<div class='col-md-6'>
<h6>Propriété d'orthogonalité</h6>
<p>Les dimensions canoniques sont <strong>non corrélées</strong> :</p>
<ul>
  <li>r(U₁, U₂) = 0</li>
  <li>r(V₁, V₂) = 0</li>
  <li>r(U₁, V₂) = 0</li>
  <li>r(U₂, V₁) = 0</li>
</ul>
<p>Chaque dimension apporte une information <em>nouvelle</em>
non contenue dans les autres.</p>

<h6 class='mt-3'>Combien de dimensions retenir ?</h6>
<table class='table table-sm table-bordered'>
<thead class='table-light'>
<tr><th>Critère</th><th>Règle</th></tr>
</thead><tbody>
<tr><td>Statistique</td>
    <td>Wilks Λ séquentiel p &lt; 0.05</td></tr>
<tr><td>Pratique</td>
    <td>Rc² &gt; 0.10 (au moins 10% de variance)</td></tr>
<tr><td>Redondance</td>
    <td>Rd(Y|X) &gt; 0.05 par dimension</td></tr>
</tbody></table>
</div>
</div>
        ")
      ))), br(),
      fluidRow(column(12, card(
        card_header("Illustration — décomposition en dimensions"),
        plotOutput("plot_concept_dims", height="300px")
      )))
    ) # fin Dimensions multiples

  ) # fin navset Concepts
), # fin Concepts

nav_panel("📖 Théorie", br(),
  fluidRow(
    column(6, card(card_header("🏗️ Principe de la CANCOR"), withMathJax(), HTML("
<h5>Objectif</h5>
<p>Trouver des combinaisons linéaires <strong>U = a'X</strong> et <strong>V = b'Y</strong>
telles que la corrélation entre U et V soit <em>maximale</em>.</p>
<p>$$U_k = a_{k1}X_1 + a_{k2}X_2 + \\cdots + a_{kp}X_p$$</p>
<p>$$V_k = b_{k1}Y_1 + b_{k2}Y_2 + \\cdots + b_{kq}Y_q$$</p>
<p>On obtient <strong>s = min(p, q)</strong> paires canoniques,
chacune orthogonale aux précédentes et expliquant le maximum
de variance résiduelle.</p>

<h5>Exemple numérique simple (p=2, q=2)</h5>
<p>Supposons :</p>
<ul style='font-size:0.9rem;'>
  <li>X₁ = aptitude verbale, X₂ = aptitude numérique</li>
  <li>Y₁ = note en français, Y₂ = note en maths</li>
</ul>
<p>La CANCOR trouve des poids a₁, a₂, b₁, b₂ tels que :</p>
<p>$$U_1 = a_1 X_1 + a_2 X_2$$
$$V_1 = b_1 Y_1 + b_2 Y_2$$</p>
<p>et la corrélation r(U₁, V₁) = <strong>Rc₁</strong> est maximale.</p>
<p>Si Rc₁ = 0.85, on peut dire que <em>la meilleure combinaison linéaire
des aptitudes est corrélée à 0.85 avec la meilleure combinaison linéaire
des notes</em>.</p>

<h5>Matrices de corrélation</h5>
<p>$$R = \\begin{pmatrix} R_{xx} & R_{xy} \\\\ R_{yx} & R_{yy} \\end{pmatrix}$$</p>
<ul>
  <li><strong>Rxx</strong> — corrélations entre variables X</li>
  <li><strong>Ryy</strong> — corrélations entre variables Y</li>
  <li><strong>Rxy</strong> — corrélations inter-ensembles (le cœur de l'analyse)</li>
</ul>
<p>Exemple numérique :</p>
<p>$$R_{xx} = \\begin{pmatrix} 1 & 0.60 \\\\ 0.60 & 1 \\end{pmatrix} \\quad
   R_{yy} = \\begin{pmatrix} 1 & 0.55 \\\\ 0.55 & 1 \\end{pmatrix} \\quad
   R_{xy} = \\begin{pmatrix} 0.70 & 0.40 \\\\ 0.35 & 0.75 \\end{pmatrix}$$</p>
<p style='font-size:0.85rem; color:gray;'>
Rxx montre que les deux aptitudes sont modérément corrélées (r=0.60).
Rxy montre que l'aptitude verbale prédit surtout les notes en français (r=0.70),
et l'aptitude numérique surtout les maths (r=0.75).</p>

<h5>Solution par valeurs propres</h5>
<p>Les corrélations canoniques Rc₁ ≥ Rc₂ ≥ ... ≥ rcs sont les racines carrées
des valeurs propres de :</p>
<p>$$M = R_{xx}^{-1} R_{xy} R_{yy}^{-1} R_{yx}$$</p>
<p style='font-size:0.85rem;'>Les vecteurs propres de M donnent les coefficients
canoniques <strong>a</strong> (pour X), et ceux de M' donnent <strong>b</strong> (pour Y).</p>
    "))),

    column(6, card(card_header("📐 Concepts clés"), withMathJax(), HTML("
<h5>Coefficients canoniques</h5>
<p>Analogues aux coefficients β de la régression multiple :</p>
<ul style='font-size:0.9rem;'>
  <li><strong>Bruts</strong> — appliqués aux données originales pour calculer les scores U et V</li>
  <li><strong>Standardisés</strong> — appliqués aux données centrées-réduites,
      permettent de comparer les contributions relatives des variables</li>
</ul>
<div class='alert alert-warning p-2' style='font-size:0.85rem;'>
⚠️ <strong>Mise en garde :</strong> Comme en régression, les coefficients
sont instables en présence de <strong>multicolinéarité</strong> entre variables
du même ensemble. Préférez la structure canonique pour l'interprétation.
</div>

<h5>Structure canonique (loadings)</h5>
<p>Corrélations entre les variables originales et les variables canoniques :</p>
<p>$$r(X_j, U_k) \\quad \\text{et} \\quad r(Y_j, V_k)$$</p>
<p>Plus stables et interprétables que les coefficients.</p>
<p><strong>Règles de coupure (Comrey, 1973) :</strong></p>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>|r|</th><th>Interprétation</th></tr>
</thead><tbody>
<tr><td>&lt; 0.30</td><td>Négligeable</td></tr>
<tr><td>0.30 – 0.44</td><td>Substantiel</td></tr>
<tr><td>0.45 – 0.70</td><td>Important</td></tr>
<tr><td>&gt; 0.71</td><td>Fort (≥ 50% de variance commune)</td></tr>
</tbody></table>

<h5>Adéquacité et redondance</h5>
<p>$$VE_k(X) = \\frac{1}{p}\\sum_{j=1}^{p} r^2(X_j, U_k)$$</p>
<p>$$Rd_k(Y|X) = VE_k(Y) \\times rc_k^2$$</p>

<div class='alert alert-danger p-2 mt-2' style='font-size:0.85rem;'>
⚠️ <strong>Piège fréquent :</strong> Une Rc₁ élevée n'implique pas
une redondance élevée !<br/>
<strong>Exemple :</strong> Rc₁ = 0.90 mais Ad(Y) = 0.30<br/>
→ Rd(Y|X) = 0.30 × 0.81 = <strong>0.243 seulement</strong><br/>
Seulement 24% de la variance de Y est expliquée par X !
</div>

<h5>Tests de signification</h5>
<table class='table table-sm table-bordered mt-2'>
<thead class='table-light'>
  <tr><th>Critère</th><th>Formule</th><th>Recommandation</th></tr>
</thead><tbody>
  <tr><td>Wilks Λ</td><td>∏(1−Rc²ₖ)</td><td>✅ Le plus utilisé</td></tr>
  <tr><td>Pillai</td><td>ΣRc²ₖ</td><td>✅ Le plus robuste</td></tr>
  <tr><td>Hotelling</td><td>ΣRc²ₖ/(1−Rc²ₖ)</td><td>Grand N</td></tr>
  <tr><td>Roy</td><td>Rc²₁ max</td><td>⚠️ Conservateur</td></tr>
</tbody></table>
<p style='font-size:0.85rem;'>Le test est <strong>séquentiel</strong> : on teste d'abord
toutes les dimensions ensemble, puis en retirant Rc₁, etc. On s'arrête à la
première dimension non significative.</p>
    ")))
  )
), # fin Théorie

        nav_panel("🔗 Cas particuliers", br(),
          fluidRow(column(12, card(
            card_header("La CANCOR comme cas général"),
            card_body(withMathJax(), HTML("
<p>La corrélation canonique est la méthode la plus générale pour étudier
les relations entre deux ensembles de variables. Plusieurs méthodes classiques
en sont des <strong>cas particuliers</strong> :</p>
<table class='table table-bordered table-hover mt-3'>
<thead class='table-primary'>
<tr><th>Méthode</th><th>Ensemble X</th><th>Ensemble Y</th><th>Lien avec CANCOR</th></tr>
</thead><tbody>
<tr>
  <td><strong>Corrélation de Pearson</strong></td>
  <td>1 variable continue</td><td>1 variable continue</td>
  <td>Rc₁ = r de Pearson</td>
</tr>
<tr class='table-light'>
  <td><strong>Régression multiple</strong></td>
  <td>p variables continues</td><td>1 variable continue</td>
  <td>Rc₁ = R (corr. multiple)<br/>Rc₁² = R²</td>
</tr>
<tr>
  <td><strong>Corr. point-bisériale</strong></td>
  <td>1 variable continue</td><td>1 variable dichotomique</td>
  <td>Rc₁ = r point-bisériale</td>
</tr>
<tr class='table-light'>
  <td><strong>Régression logistique</strong></td>
  <td>p variables continues</td><td>1 variable dichotomique</td>
  <td>Rc₁² ≈ R² de Nagelkerke</td>
</tr>
<tr>
  <td><strong>AFD / MANOVA</strong></td>
  <td>p variables continues</td><td>k-1 variables dummy</td>
  <td>Fonctions discriminantes = fonctions canoniques<br/>Rc₁² = η²</td>
</tr>
<tr class='table-light'>
  <td><strong>Analyse des correspondances</strong></td>
  <td>R-1 dummy (lignes)</td><td>C-1 dummy (colonnes)</td>
  <td>Équivalent sur tableau de contingence RxC</td>
</tr>
<tr>
  <td><strong>CANCOR général</strong></td>
  <td>p variables quelconques</td><td>q variables quelconques</td>
  <td>Cas le plus général ⭐</td>
</tr>
</tbody></table>
<div class='row mt-3'>
<div class='col-md-6'>
<div class='alert alert-info'>
<h6>💡 Schéma de la généralité</h6>
<p>$$\\underbrace{r}_{p=q=1} \\subset \\underbrace{R}_{q=1} \\subset
\\underbrace{\\text{AFD}}_{Y=\\text{dummy}} \\subset
\\underbrace{\\mathbf{rc}}_{p,q \\geq 1}$$</p>
</div>
</div>
<div class='col-md-6'>
<div class='alert alert-warning'>
<h6>⚠️ Limites</h6>
<ul style='font-size:0.9rem;margin-bottom:0;'>
  <li>Suppose la <strong>linéarité</strong> des relations</li>
  <li>Sensible à la <strong>multicolinéarité</strong></li>
  <li>Exige N >> p + q</li>
  <li>rc élevé ≠ redondance élevée</li>
</ul>
</div>
</div>
</div>
            "))
          )))
        ), # fin Cas particuliers

nav_panel("🔢 Séquence analytique", br(),
  fluidRow(column(12, card(
    card_header("Étapes de l'analyse canonique"),
    card_body(HTML("
<table class='table table-bordered table-hover'>
<thead class='table-primary'>
<tr><th>Étape</th><th>Action</th><th>Résultat attendu</th><th>Questions guides</th></tr>
</thead><tbody>

<tr class='table-light'>
  <td><strong>1</strong></td>
  <td>Vérifier les conditions d'application</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>N ≥ 10 × (p + q)</li>
      <li>Variables quantitatives continues</li>
      <li>Relations linéaires entre X et Y</li>
      <li>Absence de multicolinéarité excessive</li>
      <li>Pas de valeurs aberrantes extrêmes</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Mon N est-il suffisant ?<br/>
    Y a-t-il des corrélations > 0.90 dans Rxx ou Ryy ?
  </td>
</tr>

<tr>
  <td><strong>2</strong></td>
  <td>Examiner les matrices Rxx, Ryy, Rxy</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>Rxx et Ryy : structure interne des ensembles</li>
      <li>Rxy : associations directes inter-ensembles</li>
      <li>Indice d'adéquation : Rxy non nulle</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Rxy contient-elle des valeurs substantielles (|r| > 0.30) ?<br/>
    La CANCOR sera-t-elle informative ?
  </td>
</tr>

<tr class='table-light'>
  <td><strong>3</strong></td>
  <td>Extraire les corrélations canoniques Rc₁ ≥ Rc₂ ≥ ... ≥ rcs</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>s = min(p, q) corrélations canoniques</li>
      <li>Ordonnées de la plus forte à la plus faible</li>
      <li>Rc² = proportion de variance partagée</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Quelle est la valeur de Rc₁ ?<br/>
    Rc₁² > 0.10 ? La relation est-elle substantielle ?
  </td>
</tr>

<tr>
  <td><strong>4</strong></td>
  <td>Tester la signification (Wilks Λ séquentiel)</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>Test H₀ : Rc₁ = Rc₂ = ... = rcs = 0</li>
      <li>Puis H₀ : Rc₂ = ... = rcs = 0, etc.</li>
      <li>Retenir les dimensions significatives</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Combien de dimensions sont significatives (p &lt; .05) ?<br/>
    Les 4 critères concordent-ils ?<br/>
    Si N &lt; 50 : utiliser le test de permutation.
  </td>
</tr>

<tr class='table-light'>
  <td><strong>5</strong></td>
  <td>Interpréter les coefficients standardisés</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>Contribution relative de chaque variable</li>
      <li>Signe = direction de la contribution</li>
      <li>⚠️ Instables si multicolinéarité</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Quelles variables X ont les plus grands |coef| sur U₁ ?<br/>
    Le signe est-il cohérent avec la théorie ?<br/>
    Y a-t-il des contradictions avec les loadings ?
  </td>
</tr>

<tr>
  <td><strong>6</strong></td>
  <td>Examiner la structure canonique (loadings)</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>r(Xⱼ, Uₖ) et r(Yⱼ, Vₖ)</li>
      <li>Plus stables que les coefficients</li>
      <li>Règle de coupure : |r| ≥ 0.30</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Quelles variables X définissent U₁ (|r| ≥ 0.30) ?<br/>
    Quelles variables Y définissent V₁ ?<br/>
    La structure est-elle interprétable substantiellement ?
  </td>
</tr>

<tr class='table-light'>
  <td><strong>7</strong></td>
  <td>Calculer et interpréter la redondance</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>Ad(X) et Ad(Y) : adéquacité</li>
      <li>Rd(Y|X) = Ad(Y) × Rc²</li>
      <li>Stewart-Love = Σ Rd sur toutes dimensions</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Ad(Y) est-elle suffisante (> 0.25) ?<br/>
    Rd(Y|X) total : quelle proportion de Y est expliquée par X ?<br/>
    rc élevé mais Rd faible → relation statistique sans intérêt pratique !
  </td>
</tr>

<tr>
  <td><strong>8</strong></td>
  <td>Visualiser — Biplot et scores canoniques</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>Biplot : individus + variables sur même graphique</li>
      <li>Scores U_k vs V_k : force de rc_k visible</li>
      <li>Identifier individus atypiques</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Y a-t-il des groupes d'individus distincts ?<br/>
    Y a-t-il des valeurs aberrantes ?<br/>
    Les flèches X et Y pointent-elles dans le même sens ?
  </td>
</tr>

<tr class='table-light'>
  <td><strong>9</strong></td>
  <td>Rédiger l'interprétation</td>
  <td>
    <ul style='margin:0; font-size:0.85rem;'>
      <li>Nommer chaque dimension canonique</li>
      <li>Décrire la relation inter-ensembles</li>
      <li>Quantifier l'importance pratique (Rd)</li>
    </ul>
  </td>
  <td style='font-size:0.85rem;'>
    Quel nom donner à U₁ et V₁ (ex: «aptitude générale» vs «rendement scolaire») ?<br/>
    La relation est-elle pratiquement significative ?
  </td>
</tr>

</tbody></table>

<div class='row mt-3'>
<div class='col-md-4'>
<div class='alert alert-warning'>
<strong>⚠️ Règle empirique N</strong><br/>
N ≥ 10 × (p + q)<br/>
<small>Ex: p=3, q=3 → N ≥ 60 minimum<br/>
Idéalement N ≥ 200 pour stabilité</small>
</div>
</div>
<div class='col-md-4'>
<div class='alert alert-danger'>
<strong>⚠️ Piège rc vs Rd</strong><br/>
Rc₁ = 0.90 ≠ 81% de variance expliquée !<br/>
<small>Si Ad(Y) = 0.30 :<br/>
Rd(Y|X) = 0.30 × 0.81 = <strong>0.24</strong><br/>
Seulement 24% de Y expliqué par X</small>
</div>
</div>
<div class='col-md-4'>
<div class='alert alert-info'>
<strong>💡 Ordre d'interprétation</strong><br/>
1. Tests → combien de dimensions ?<br/>
2. Structure → quelles variables ?<br/>
3. Redondance → importance pratique ?<br/>
4. Biplot → cas particuliers ?
</div>
</div>
</div>
    "))
  )))
), # fin Séquence

      ) # fin navset Introduction
    ), # fin Introduction

    # ════════════════════════════════════════════════════════════════════════
    # 2. DONNÉES
    # ════════════════════════════════════════════════════════════════════════
    nav_panel("📋 Données", br(),
      uiOutput("data_context"),
      fluidRow(
        column(4, card(card_header("Structure"),
          verbatimTextOutput("data_summary"))),
        column(8, card(card_header("Aperçu (10 premières lignes)"),
          DTOutput("data_table")))
      ), br(),
      fluidRow(
        column(6, card(
          card_header(
            "Matrice Rxx (corrélations entre X)",
            actionButton("info_rxx", "ℹ️",
                         class="btn-link btn-sm p-0 ms-2")),
          plotOutput("plot_rxx", height="280px"))),
        column(6, card(
          card_header(
            "Matrice Ryy (corrélations entre Y)",
            actionButton("info_ryy", "ℹ️",
                         class="btn-link btn-sm p-0 ms-2")),
          plotOutput("plot_ryy", height="280px")))
      ), br(),
      fluidRow(
        column(12, card(
          card_header(
            "Matrice Rxy (corrélations inter-ensembles)",
            actionButton("info_rxy", "ℹ️",
                         class="btn-link btn-sm p-0 ms-2")),
          plotOutput("plot_rxy", height="220px")))
      ), br(),
      card(card_header("💾 Export et syntaxe"),
        fluidRow(
          column(6,
            tags$h6("Données", style="font-weight:bold;"),
            fluidRow(
              column(7, selectInput("export_format", "Format",
                choices=c("CSV (.csv)"="csv","Stata (.dta)"="dta","SPSS (.sav)"="sav"))),
              column(5, br(), downloadButton("export_data", "⬇️ Télécharger",
                class="btn-primary btn-sm w-100"))
            )
          ),
          column(6,
            tags$h6("Syntaxe", style="font-weight:bold;"),
            fluidRow(
              column(8, selectInput("syntax_logiciel", "Logiciel",
                choices=c("R (CCA)"="r","Stata (canon)"="stata"))),
              column(4, br(), actionButton("show_syntax_modal", "👁️ Syntaxe",
                class="btn-outline-secondary btn-sm w-100"))
            )
          )
        )
      ),
      conditionalPanel("input.source_donnees == 'tableau'",
  fluidRow(column(12, card(
    card_header("📊 Saisie du tableau de contingence"),
    card_body(
      helpText("Entrez les effectifs (nombres entiers ≥ 0) :"),
      rhandsontable::rHandsontableOutput("hot_tableau"),
      br(),
      fluidRow(
        column(4, verbatimTextOutput("tab_summary")),
        column(8, plotOutput("plot_tab_mosaic", height="220px"))
      )
    )
  )))
),
    ), # fin Données

# ── Onglet Tableau RxC (visible seulement si source = tableau) ──
nav_panel("📊 Tableau RxC",
  br(),
  fluidRow(
    column(4, card(
      card_header("Dimensions et noms"),
      fluidRow(
        column(6, numericInput("tab_R", "R (lignes)",
                               min=2, max=8, value=3, step=1)),
        column(6, numericInput("tab_C", "C (colonnes)",
                               min=2, max=8, value=3, step=1))
      ),
      textInput("tab_rownames", "Noms des lignes (séparés par ,)",
                value="L1,L2,L3"),
      textInput("tab_colnames", "Noms des colonnes (séparés par ,)",
                value="C1,C2,C3"),
      hr(),
      verbatimTextOutput("tab_summary")
    )),
    column(8, card(
      card_header("Saisie des effectifs"),
      helpText("Cliquez sur une cellule pour modifier l'effectif."),
      rhandsontable::rHandsontableOutput("hot_tableau"),
      br(),
      plotOutput("plot_tab_mosaic", height="220px")
    ))
  )
),
    
    # ══════════════════════════════════════════════════════════════════════════
    # 3. ANALYSE
    # ══════════════════════════════════════════════════════════════════════════
    nav_panel("📈 Analyse",
      navset_tab(

        # ── Corrélations canoniques ──────────────────────────────────────────
        nav_panel(
          tagList("🔗 Corrélations canoniques",
            actionButton("info_rc", "ℹ️",
                         class="btn-link btn-sm p-0 ms-2",
                         style="font-size:0.85rem;")),
          br(),
          fluidRow(
            column(7, card(card_header("Tableau des corrélations canoniques"),
              DTOutput("table_rc"))),
            column(5, card(card_header("Tests globaux — 4 critères", actionButton("info_tests", "ℹ️", class="btn-link btn-sm p-0 ms-2", style="font-size:0.85rem;")),
              verbatimTextOutput("tests_wilks")))
          ), br(),
          br(),
fluidRow(column(12, card(
  card_header("📖 Guide d'interprétation — Corrélations canoniques"),
  HTML("
<div class='row'>
<div class='col-md-4'>
<h6>🔢 Que lire dans le tableau ?</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Colonne</th><th>Ce que ça mesure</th></tr>
</thead><tbody>
<tr><td><strong>rc</strong></td>
    <td>Corrélation maximale possible entre une combinaison de X et une combinaison de Y.
        Toujours entre 0 et 1.</td></tr>
<tr><td><strong>Rc²</strong></td>
    <td>Proportion de variance <em>partagée</em> entre U_k et V_k.
        Analogue au R² de la régression.</td></tr>
<tr><td><strong>Wilks Λ</strong></td>
    <td>Test séquentiel. Proche de 0 = relation forte.
        Proche de 1 = relation nulle.</td></tr>
<tr><td><strong>p-value</strong></td>
    <td>Signification statistique de cette dimension
        ET de toutes les suivantes.</td></tr>
</tbody></table>
</div>

<div class='col-md-4'>
<h6>📏 Repères d'interprétation de rc</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>rc</th><th>Rc²</th><th>Relation</th></tr>
</thead><tbody>
<tr class='table-danger'><td>&lt; 0.10</td><td>&lt; 0.01</td><td>Négligeable</td></tr>
<tr class='table-warning'><td>0.10 – 0.29</td><td>0.01 – 0.08</td><td>Faible</td></tr>
<tr><td>0.30 – 0.49</td><td>0.09 – 0.24</td><td>Modérée</td></tr>
<tr class='table-success'><td>0.50 – 0.69</td><td>0.25 – 0.48</td><td>Forte</td></tr>
<tr class='table-success'><td>≥ 0.70</td><td>≥ 0.49</td><td>Très forte</td></tr>
</tbody></table>
<p style='font-size:0.8rem; color:gray;'>
Note : ces repères sont indicatifs — le contexte substantiel prime toujours.
</p>
</div>

<div class='col-md-4'>
<h6>⚠️ Points de vigilance</h6>
<div class='alert alert-warning p-2' style='font-size:0.85rem;'>
<strong>Test séquentiel :</strong> la p-value de Rc₁ teste
<em>toutes</em> les dimensions simultanément. On s'arrête
à la première dimension non significative.
</div>
<div class='alert alert-danger p-2 mt-2' style='font-size:0.85rem;'>
<strong>Piège majeur :</strong> rc élevé ≠ redondance élevée !<br/>
Une Rc₁ = 0.90 avec Ad(Y) = 0.30 donne<br/>
Rd(Y|X) = 0.30 × 0.81 = <strong>0.24 seulement</strong>.<br/>
Consultez toujours l'onglet <strong>Redondance</strong>.
</div>
<div class='alert alert-info p-2 mt-2' style='font-size:0.85rem;'>
<strong>Si N &lt; 50 :</strong> préférez le test de permutation
(onglet 🎲 Permutation) qui ne dépend d'aucune hypothèse
distributionnelle.
</div>
</div>
</div>
  "))))

), # fin Corrélations

        # ── Fonctions canoniques ─────────────────────────────────────────────
# ── Fonctions canoniques ─────────────────────────────────────────────────────
nav_panel(
  tagList(
    "📐 Fonctions canoniques",
    actionButton("info_coef", "ℹ️",
                 class="btn-link btn-sm p-0 ms-2",
                 style="font-size:0.85rem;")
  ),
  br(),
  fluidRow(
    column(6, card(card_header("Coefficients bruts — Ensemble X"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_coef_x_raw")))),
    column(6, card(card_header("Coefficients bruts — Ensemble Y"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_coef_y_raw"))))
  ), br(),
  fluidRow(
    column(6, card(card_header("Coefficients standardisés — Ensemble X"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_coef_x_std")))),
    column(6, card(card_header("Coefficients standardisés — Ensemble Y"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_coef_y_std"))))
  ), br(),
  fluidRow(
    column(12, card(card_header("🤖 Interprétation des fonctions"),
      verbatimTextOutput("interp_fonctions")))
  ),
  br(),
fluidRow(column(12, card(
  card_header("📖 Guide d'interprétation — Fonctions canoniques"),
  HTML("
<div class='row'>
<div class='col-md-6'>
<h6>Coefficients bruts vs standardisés</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th></th><th>Bruts</th><th>Standardisés</th></tr>
</thead><tbody>
<tr><td><strong>Usage</strong></td>
    <td>Calculer les scores U et V sur de nouvelles données</td>
    <td>Comparer les contributions relatives des variables</td></tr>
<tr><td><strong>Interprétation</strong></td>
    <td>Difficile — dépend des unités de mesure</td>
    <td>Analogue aux coefficients β de la régression</td></tr>
<tr><td><strong>Stabilité</strong></td>
    <td>Sensible à la multicolinéarité</td>
    <td>Idem — préférer les loadings pour interpréter</td></tr>
</tbody></table>

<h6 class='mt-3'>Comment lire les coefficients ?</h6>
<ul style='font-size:0.85rem;'>
  <li>Un <strong>grand |coef|</strong> indique une contribution importante à la fonction canonique</li>
  <li>Le <strong>signe</strong> indique la direction de la contribution</li>
  <li>Des signes <strong>opposés</strong> entre deux variables suggèrent qu'elles s'opposent
      dans la définition de la fonction canonique</li>
  <li>Des coefs proches de <strong>0</strong> indiquent une contribution négligeable</li>
</ul>
</div>

<div class='col-md-6'>
<h6>⚠️ Mise en garde : multicolinéarité</h6>
<div class='alert alert-warning p-2' style='font-size:0.85rem;'>
Comme en régression multiple, si deux variables X sont très corrélées
entre elles (|r| > 0.70 dans Rxx), leurs coefficients peuvent être
instables et même changer de signe d'un échantillon à l'autre.<br/><br/>
<strong>Solution :</strong> interpréter la <strong>structure canonique</strong>
(loadings) plutôt que les coefficients — elle est plus stable et plus
interprétable (onglet 🏗️ Structure canonique).
</div>

<h6 class='mt-3'>💡 Recommandation de Timm (2002)</h6>
<div class='alert alert-info p-2' style='font-size:0.85rem;'>
<ol style='margin-bottom:0;'>
  <li>Utilisez les <strong>coefficients standardisés</strong>
      pour identifier les variables candidates à l'interprétation</li>
  <li>Confirmez avec la <strong>structure canonique</strong> (loadings)</li>
  <li>En cas de contradiction → faites confiance aux loadings</li>
  <li>Donnez un <strong>nom substantiel</strong> à chaque dimension canonique
      (ex: «aptitude verbale» pour U₁)</li>
</ol>
</div>
</div>
</div>
  "))))
), # fin Fonctions canoniques

# ── Structure canonique ──────────────────────────────────────────────────────
nav_panel(
  tagList(
    "🏗️ Structure canonique",
    actionButton("info_loadings", "ℹ️",
                 class="btn-link btn-sm p-0 ms-2",
                 style="font-size:0.85rem;")
  ),
  br(),
  fluidRow(
    column(6, card(card_header("Loadings X → U"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_load_x")))),
    column(6, card(card_header("Loadings Y → V"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_load_y"))))
  ), br(),
  fluidRow(
    column(6, card(card_header("Corrélations croisées X → V"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_cross_x")))),
    column(6, card(card_header("Corrélations croisées Y → U"),
      div(style="max-height:300px;overflow-y:auto;",
          DTOutput("table_cross_y"))))
  ), br(),
  fluidRow(
    column(12, card(card_header("Heatmap des loadings"),
      plotOutput("plot_loadings", height="320px")))
  ),
  br(),
fluidRow(column(12, card(
  card_header("📖 Guide d'interprétation — Structure canonique"),
  HTML("
<div class='row'>
<div class='col-md-4'>
<h6>Qu'est-ce qu'un loading ?</h6>
<p style='font-size:0.85rem;'>
Un loading r(Xⱼ, Uₖ) est simplement la <strong>corrélation</strong>
entre la variable originale Xⱼ et la variable canonique Uₖ.
Il mesure dans quelle mesure Xⱼ contribue à définir la k-ème dimension canonique.
</p>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>|loading|</th><th>Interprétation</th></tr>
</thead><tbody>
<tr><td>&lt; 0.30</td><td>Négligeable</td></tr>
<tr><td>0.30 – 0.44</td><td>Substantiel ✓</td></tr>
<tr><td>0.45 – 0.70</td><td>Important ✓✓</td></tr>
<tr><td>&gt; 0.71</td><td>Fort ✓✓✓</td></tr>
</tbody></table>
</div>

<div class='col-md-4'>
<h6>Loadings vs Corrélations croisées</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th></th><th>Loadings</th><th>Corr. croisées</th></tr>
</thead><tbody>
<tr><td><strong>Notation</strong></td>
    <td>r(Xⱼ, Uₖ)<br/>r(Yⱼ, Vₖ)</td>
    <td>r(Xⱼ, Vₖ)<br/>r(Yⱼ, Uₖ)</td></tr>
<tr><td><strong>Mesure</strong></td>
    <td>Lien variable → sa propre fonction canonique</td>
    <td>Lien variable → fonction canonique de l'autre ensemble</td></tr>
<tr><td><strong>Usage</strong></td>
    <td>Interpréter la structure interne</td>
    <td>Mesurer les associations inter-ensembles directes</td></tr>
<tr><td><strong>Lien</strong></td>
    <td colspan='2' style='text-align:center;'>
    r(Xⱼ, Vₖ) = r(Xⱼ, Uₖ) × Rcₖ</td></tr>
</tbody></table>
</div>

<div class='col-md-4'>
<h6>💡 Comment interpréter la heatmap ?</h6>
<ul style='font-size:0.85rem;'>
  <li><strong>Bleu foncé</strong> → loading positif fort</li>
  <li><strong>Orange foncé</strong> → loading négatif fort</li>
  <li><strong>Blanc</strong> → loading négligeable</li>
  <li>Une <strong>colonne colorée</strong> indique une dimension bien définie</li>
  <li>Une <strong>colonne pâle</strong> indique une dimension diffuse — difficile à interpréter</li>
</ul>
<div class='alert alert-success p-2 mt-2' style='font-size:0.85rem;'>
<strong>Avantage sur les coefficients :</strong><br/>
Les loadings sont <em>moins sensibles</em> à la multicolinéarité
et plus stables d'un échantillon à l'autre. C'est l'indicateur
privilégié pour l'interprétation substantielle.
</div>
</div>
</div>
  "))))
), # fin Structure canonique

        # ── Redondance ───────────────────────────────────────────────────────
nav_panel(
  tagList("📊 Redondance",
    actionButton("info_redondance", "ℹ️",
                 class="btn-link btn-sm p-0 ms-2",
                 style="font-size:0.85rem;")),
  br(),
  fluidRow(
    column(12, card(card_header("Indices de redondance"),
      verbatimTextOutput("redundancy_output")))
  ),
  br(),
fluidRow(column(12, card(
  card_header("📖 Guide d'interprétation — Indices de redondance"),
  HTML("
<div class='row'>
<div class='col-md-4'>
<h6>🔢 Que lire dans le tableau ?</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Colonne</th><th>Ce que ça mesure</th></tr>
</thead><tbody>
<tr>
  <td><strong>Rc²</strong></td>
  <td>Variance partagée entre U_k et V_k sur cette dimension.</td>
</tr>
<tr>
  <td><strong>Ad(X)</strong></td>
  <td>Proportion de variance de X expliquée par <em>sa propre</em>
      variable canonique U_k.<br/>
      Mesure si U_k représente bien l'ensemble X.</td>
</tr>
<tr>
  <td><strong>Rd(X|Y)</strong></td>
  <td>Proportion de variance de X expliquée par V_k
      (variable canonique de Y).<br/>
      <strong>= Ad(X) × Rc²</strong></td>
</tr>
<tr>
  <td><strong>Ad(Y)</strong></td>
  <td>Idem pour Y et V_k.</td>
</tr>
<tr>
  <td><strong>Rd(Y|X)</strong></td>
  <td>Proportion de variance de Y expliquée par U_k.<br/>
      <strong>La mesure pratique la plus utile.</strong></td>
</tr>
<tr>
  <td><strong>Total</strong></td>
  <td>Indice de Stewart-Love — redondance cumulée
      sur toutes les dimensions.</td>
</tr>
</tbody></table>
</div>

<div class='col-md-4'>
<h6>📏 Repères d'interprétation</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Ad(X) ou Ad(Y)</th><th>Interprétation</th></tr>
</thead><tbody>
<tr class='table-danger'><td>&lt; 0.25</td><td>U_k représente mal l'ensemble</td></tr>
<tr class='table-warning'><td>0.25 – 0.49</td><td>Représentation modérée</td></tr>
<tr class='table-success'><td>≥ 0.50</td><td>U_k représente bien l'ensemble ✓</td></tr>
</tbody></table>

<table class='table table-sm table-bordered mt-2' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Stewart-Love Rd(Y|X)</th><th>Interprétation</th></tr>
</thead><tbody>
<tr class='table-danger'><td>&lt; 0.10</td><td>Redondance faible</td></tr>
<tr class='table-warning'><td>0.10 – 0.29</td><td>Redondance modérée</td></tr>
<tr class='table-success'><td>≥ 0.30</td><td>Redondance forte ✓</td></tr>
</tbody></table>

<div class='alert alert-info p-2 mt-2' style='font-size:0.85rem;'>
<strong>Note :</strong> Rd(X|Y) ≠ Rd(Y|X) en général —
la redondance n'est <em>pas symétrique</em>,
contrairement à la corrélation canonique rc.
</div>
</div>

<div class='col-md-4'>
<h6>⚠️ Le piège classique</h6>
<div class='alert alert-danger p-2' style='font-size:0.85rem;'>
<strong>rc élevé ≠ redondance élevée !</strong><br/><br/>
<strong>Exemple :</strong><br/>
Rc₁ = 0.90 → Rc₁² = 0.81<br/>
Ad(Y) = 0.30 (U₁ ne représente que 30% de Y)<br/>
<strong>Rd(Y|X) = 0.30 × 0.81 = 0.243</strong><br/><br/>
Malgré une rc très élevée, seulement <strong>24%</strong>
de la variance de Y est expliquée par X !<br/><br/>
Ce paradoxe survient quand les variables canoniques
ne représentent qu'une partie de leur ensemble.
</div>

<h6 class='mt-3'>💡 Lien avec d'autres méthodes</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Cas</th><th>Rd(Y|X) équivaut à</th></tr>
</thead><tbody>
<tr><td>Régression (q=1)</td><td>R² de la régression</td></tr>
<tr><td>Point-bisériale</td><td>r²_pb</td></tr>
<tr><td>Logistique</td><td>R² Cox-Snell</td></tr>
<tr><td>AFD</td><td>η² (rapport de corrélation)</td></tr>
</tbody></table>
</div>
</div>
  "))))
), # fin Redondance

        # ── Permutation ──────────────────────────────────────────────────────
nav_panel(
  tagList("🎲 Permutation",
    actionButton("info_perm", "ℹ️",
                 class="btn-link btn-sm p-0 ms-2",
                 style="font-size:0.85rem;")),
  br(),
  fluidRow(
    column(3, card(card_header("Test"),
      sliderInput("nboot", "Permutations",
                  min=1000, max=100000, value=5000, step=500),
      actionButton("run_perm", "▶️ Lancer",
             class="btn-primary",
             style="width:150px;"),
      br(),
      verbatimTextOutput("perm_results")
    )),
    column(8, card(card_header("Distribution de permutation"),
      plotOutput("plot_perm", height="320px")))
  ),
  br(),
fluidRow(column(12, card(
  card_header("📖 Guide d'interprétation — Test de permutation"),
  HTML("
<div class='row'>
<div class='col-md-6'>
<h6>📊 Comment lire le graphique ?</h6>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Élément</th><th>Interprétation</th></tr>
</thead><tbody>
<tr>
  <td><strong>Histogramme</strong></td>
  <td>Distribution de Wilks Λ sous H₀ — ce qu'on observerait
      si X et Y étaient totalement indépendants</td>
</tr>
<tr>
  <td><strong>Ligne rouge</strong></td>
  <td>Valeur de Wilks Λ observée sur vos données</td>
</tr>
<tr>
  <td>Ligne rouge <strong>à gauche</strong> de la distribution</td>
  <td>p-value petite → relation significative ✅</td>
</tr>
<tr>
  <td>Ligne rouge <strong>au milieu</strong> de la distribution</td>
  <td>p-value grande → relation non significative ❌</td>
</tr>
</tbody></table>
</div>
<div class='col-md-6'>
<h6>💡 Rappel</h6>
<ul style='font-size:0.85rem;'>
  <li>Wilks Λ <strong>proche de 0</strong> = relation forte</li>
  <li>Wilks Λ <strong>proche de 1</strong> = relation nulle</li>
  <li>La p-value = proportion de permutations avec Λ ≤ Λ observé</li>
  <li>Préférer ce test si <strong>N &lt; 50</strong> ou non-normalité suspectée</li>
  <li>9 999 permutations donnent une p-value précise à <strong>0.0001</strong> près</li>
</ul>
</div>
</div>
  "))))
), # fin Permutation

        # ── Graphiques ───────────────────────────────────────────────────────
nav_panel(
  tagList("🖼️ Graphiques",
    actionButton("info_graphiques", "ℹ️",
                 class="btn-link btn-sm p-0 ms-2",
                 style="font-size:0.85rem;")),
  br(),
  fluidRow(
    column(6, card(
  card_header("Biplot — individus et variables", actionButton("info_biplot", "ℹ️", class="btn-link btn-sm p-0 ms-2", style="font-size:0.85rem;")),
  fluidRow(
    column(6, selectInput("biplot_dim1", "Axe horizontal",
                          choices=c("Dim 1"=1), selected=1)),
    column(6, selectInput("biplot_dim2", "Axe vertical",
                          choices=c("Dim 2"=2), selected=2))
  ),
  helpText("Points = individus | Flèches = loadings X (bleu) et Y (orange)"),
  plotOutput("plot_biplot", height="380px"))),

    column(6, card(
      card_header("Scores canoniques U_k vs V_k", actionButton("info_scores", "ℹ️", class="btn-link btn-sm p-0 ms-2", style="font-size:0.85rem;")),
      selectInput("dim_uv", "Dimension",
                  choices=c("Dim 1"=1,"Dim 2"=2,"Dim 3"=3,
                            "Dim 4"=4,"Dim 5"=5,"Dim 6"=6),
                  selected=1),
      plotOutput("plot_uv", height="350px")))
  ),
  br(),
  fluidRow(column(12, card(
    card_header("Cercle des corrélations",
                actionButton("info_cercle", "ℹ️",
                             class="btn-link btn-sm p-0 ms-2",
                             style="font-size:0.85rem;")),
    helpText("Chaque variable est placée selon ses coefficients de structure sur les deux dimensions choisies pour le biplot (menus ci-dessus). Plus une flèche s'approche du cercle unité, mieux la variable est représentée ; le cercle pointillé interne marque le seuil 0,30."),
    plotOutput("plot_cercle", height="430px")))),
  br(),
fluidRow(column(12, card(
  card_header("📖 Guide d'interprétation — Graphiques canoniques"),
  HTML("
<div class='row'>
<div class='col-md-6'>
<h6>🔵 Biplot canonique</h6>
<p style='font-size:0.85rem;'>
Le biplot superpose <strong>deux représentations</strong> sur le même graphique :
les <em>individus</em> (points gris) positionnés selon leurs scores canoniques,
et les <em>variables</em> (flèches colorées) selon leurs loadings.
</p>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Élément</th><th>Interprétation</th></tr>
</thead><tbody>
<tr>
  <td>Flèche <strong>longue</strong></td>
  <td>Variable bien représentée sur ces 2 dimensions</td>
</tr>
<tr>
  <td>Flèche <strong>courte</strong></td>
  <td>Variable mal représentée — chercher sur d'autres dimensions</td>
</tr>
<tr>
  <td>Flèches <strong>parallèles</strong></td>
  <td>Variables fortement corrélées positivement</td>
</tr>
<tr>
  <td>Flèches <strong>opposées</strong> (180°)</td>
  <td>Variables fortement corrélées négativement</td>
</tr>
<tr>
  <td>Flèches <strong>perpendiculaires</strong> (90°)</td>
  <td>Variables non corrélées</td>
</tr>
<tr>
  <td>Flèche X et flèche Y <strong>dans le même sens</strong></td>
  <td>Ces variables X et Y sont positivement liées inter-ensembles</td>
</tr>
<tr>
  <td>Point <strong>éloigné</strong> du nuage</td>
  <td>Individu atypique — valeur aberrante potentielle</td>
</tr>
<tr>
  <td><strong>Groupes</strong> de points distincts</td>
  <td>Structure latente dans les données — sous-populations</td>
</tr>
</tbody></table>

<div class='alert alert-warning p-2 mt-2' style='font-size:0.85rem;'>
<strong>⚠️ Sélection des dimensions :</strong> Utilisez les menus
<em>Axe horizontal</em> et <em>Axe vertical</em> pour explorer
toutes les paires de dimensions canoniques significatives.
Dim 1 × Dim 2 est rarement suffisant si s ≥ 3.
</div>
</div>

<div class='col-md-6'>
<h6>🟢 Scores canoniques U_k vs V_k</h6>
<p style='font-size:0.85rem;'>
Ce graphique montre directement la <strong>relation canonique</strong>
entre les deux ensembles sur la dimension k.
La corrélation entre les points et la droite de régression
est exactement <strong>rc_k</strong>.
</p>
<table class='table table-sm table-bordered' style='font-size:0.85rem;'>
<thead class='table-light'>
<tr><th>Observation</th><th>Interprétation</th></tr>
</thead><tbody>
<tr>
  <td>Points <strong>serrés</strong> autour de la droite</td>
  <td>rc élevé — relation forte entre les deux ensembles</td>
</tr>
<tr>
  <td>Points <strong>dispersés</strong></td>
  <td>rc faible — relation canonique peu marquée</td>
</tr>
<tr>
  <td><strong>Pente positive</strong></td>
  <td>Relation positive entre U_k et V_k</td>
</tr>
<tr>
  <td><strong>Pente négative</strong></td>
  <td>Relation négative — possible si les loadings ont des signes opposés</td>
</tr>
<tr>
  <td>Point <strong>loin de la droite</strong></td>
  <td>Individu atypique sur cette dimension</td>
</tr>
<tr>
  <td><strong>Forme en entonnoir</strong></td>
  <td>Hétéroscédasticité — variance non constante</td>
</tr>
</tbody></table>

<div class='alert alert-info p-2 mt-2' style='font-size:0.85rem;'>
<strong>💡 Utilité pratique des scores :</strong>
<ul style='margin-bottom:0;'>
  <li>Identifier des <strong>individus atypiques</strong> sur chaque dimension</li>
  <li>Former des <strong>groupes homogènes</strong> (clustering)</li>
  <li>Créer des <strong>indices composites</strong> résumant chaque ensemble</li>
  <li>Vérifier la <strong>linéarité</strong> de la relation canonique</li>
  <li>Sauvegarder les scores pour des <strong>analyses ultérieures</strong></li>
</ul>
</div>

<div class='alert alert-warning p-2 mt-2' style='font-size:0.85rem;'>
<strong>⚠️ Limite commune aux deux graphiques :</strong><br/>
Ils ne montrent que 2 dimensions à la fois. Si s ≥ 3 et que Rc₃
est significative, explorez aussi Dim 1×Dim 3 et Dim 2×Dim 3
dans le biplot, et sélectionnez Dim 3 dans le menu des scores.
</div>
</div>
</div>
  "))))
), # fin Graphiques
) # fin navset Analyse
), # fin Analyse

# ════════════════════════════════════════════════════════════════════════
# 4. COMPARAISON
# ════════════════════════════════════════════════════════════════════════
nav_panel("🔄 Comparaison",
  br(),
  uiOutput("comparaison_ui")
),
    # ════════════════════════════════════════════════════════════════════════
    # 4. SYNTAXE
    # ════════════════════════════════════════════════════════════════════════
    nav_panel("💻 Syntaxe", br(),
      fluidRow(column(12, card(
        card_header("Syntaxe générée selon vos paramètres"),
        card_body(
          fluidRow(
            column(4, selectInput("syntax_logiciel2", "Logiciel",
              choices  = c("R (CCA)"="r","Stata (canon)"="stata"),
              selected = "r")),
            column(4, br(), downloadButton("dl_syntax", "⬇️ Télécharger",
              class="btn-success btn-sm")),
            column(4, br(), actionButton("show_syntax_modal2", "👁️ Visualiser",
              class="btn-outline-secondary btn-sm"))
          )
        )
      )))
    ), # fin Syntaxe

    # ════════════════════════════════════════════════════════════════════════
    # 5. RAPPORT
    # ════════════════════════════════════════════════════════════════════════
    nav_panel("📄 Rapport", br(),
      fluidRow(column(12, card(
        card_header("Génération du rapport"),
        card_body(
          fluidRow(
            column(4,
              tags$h6("Sections à inclure :", style="font-weight:bold;"),
              checkboxGroupInput("rapport_sections", NULL,
                choices = c(
                  "Parametres de simulation" = "params",
                  "Matrices de correlation"  = "matrices",
                  "Correlations canoniques"  = "rc",
                  "Fonctions canoniques"     = "fonctions",
                  "Structure canonique"      = "structure",
                  "Redondance"               = "redondance",
                  "Graphiques"               = "graphiques"
                ),
                selected = c("params","rc","fonctions","structure",
                             "redondance","graphiques")
              ),
              hr(),
              selectInput("rapport_format", "Format",
                choices=c("HTML"="html","Word (.docx)"="docx")),
              br(),
              actionButton("gen_rapport", "⚙️ Générer",
                class="btn-primary w-100", icon=icon("file-alt")),
              br(), br(),
              actionButton("preview_rapport", "👁️ Aperçu",
                class="btn-outline-secondary w-100",
                icon=icon("eye")),
              br(), br(),
              uiOutput("dl_rapport_ui")
            ),
            column(8, card(
              card_header("Contenu du rapport"),
              HTML("
<ul style='line-height:2.0;'>
  <li>📊 Paramètres de simulation et contexte</li>
  <li>🔢 Matrices Rxx, Ryy, Rxy avec heatmaps</li>
  <li>🔗 Corrélations canoniques et tests (4 critères)</li>
  <li>📐 Coefficients bruts et standardisés avec interprétation</li>
  <li>🏗️ Structure canonique (loadings) avec règle de coupure</li>
  <li>📊 Indices de redondance (Stewart-Love)</li>
  <li>🖼️ Biplot, cercle des corrélations, scores U vs V</li>
  <li>💬 Conclusion générale automatique</li>
</ul>
              ")
            ))
          )
        )
      )))
    ) # fin Rapport

  ) # fin navset principal
) # fin page_sidebar

# ============================================================================
# SERVER
# ============================================================================
server <- function(input, output, session) {

  graine <- reactiveVal(as.integer(Sys.time()) %% 9999)
  
  # ── Cas prédéfinis — paramètres automatiques ────────────────────────────────
observeEvent(input$cas_predefini, {
  req(input$source_donnees == "predefini")
  cas <- input$cas_predefini
  params <- switch(cas,
    pearson        = list(N=100, p=1, q=1, tx="continue",    ty="continue",    kx=2, ky=2),
    regression     = list(N=100, p=3, q=1, tx="continue",    ty="continue",    kx=2, ky=2),
    point_biserial = list(N=100, p=1, q=1, tx="continue",    ty="dichotomique",kx=2, ky=2),
    logistique     = list(N=200, p=3, q=1, tx="continue",    ty="dichotomique",kx=2, ky=2),
    afd            = list(N=150, p=4, q=1, tx="continue",    ty="dummy_groupe",kx=2, ky=3),
    correspondances= list(N=200, p=3, q=3, tx="dummy",       ty="dummy",       kx=3, ky=3),
    cancor         = list(N=100, p=3, q=3, tx="continue",    ty="continue",    kx=2, ky=2))
  updateNumericInput(session, "N", value=params$N)
  updateNumericInput(session, "p", value=params$p)
  updateNumericInput(session, "q", value=params$q)
  updateSelectInput(session,  "type_x", selected=params$tx)
  updateSelectInput(session,  "type_y", selected=params$ty)
  updateNumericInput(session, "k_x", value=params$kx)
  updateNumericInput(session, "k_y", value=params$ky)
})

observe({
  req(input$source_donnees)
  if (input$source_donnees == "predefini") {
    nav_show(id="nav_principal", target="🔄 Comparaison", select=FALSE)
  } else {
    nav_hide(id="nav_principal", target="🔄 Comparaison")
  }
})

observe({
  cr <- cancor_result()
  rc <- cr$res$cor
  s  <- length(rc)
  req(s >= 1)

  choices_all <- setNames(1:s, paste("Dim", 1:s,
                                      sprintf("(rc=%.3f)", rc)))

  updateSelectInput(session, "biplot_dim1",
                    choices  = choices_all,
                    selected = 1)

  # Dim 2 : si s >= 2 seulement
  if (s >= 2) {
    updateSelectInput(session, "biplot_dim2",
                      choices  = choices_all[-1],  # exclure dim 1 par défaut
                      selected = 2)
  } else {
    updateSelectInput(session, "biplot_dim2",
                      choices  = list("N/A (s=1)"=1),
                      selected = 1)
  }

  updateSelectInput(session, "dim_uv",
                    choices  = choices_all,
                    selected = 1)
})


# ── Indicateur visuel du cas détecté ────────────────────────────────────────
output$cas_detecte_ui <- renderUI({
  gen <- sim_data_all()
  cas <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)
  div(
    tags$h6("Cas détecté", style="font-weight:bold;"),
    div(class="alert alert-info p-2",
      style="font-size:0.85rem;",
      paste(cas$icon, cas$nom), br(),
      tags$code(cas$methode, style="font-size:0.78rem;"))
  )
})
  
  observeEvent(input$resample, graine(sample.int(9999, 1)))
  observeEvent(input$seed,     graine(input$seed), ignoreInit=TRUE)

  # Synchroniser les deux selectInput de syntaxe
  observeEvent(input$syntax_logiciel,  updateSelectInput(session, "syntax_logiciel2",  selected=input$syntax_logiciel))
  observeEvent(input$syntax_logiciel2, updateSelectInput(session, "syntax_logiciel",   selected=input$syntax_logiciel2))
  observeEvent(input$export_format, {
    log <- switch(input$export_format, csv="r", dta="stata", sav="r")
    updateSelectInput(session, "syntax_logiciel",  selected=log)
    updateSelectInput(session, "syntax_logiciel2", selected=log)
  })
  
  output$sliders_rc <- renderUI({
    s <- min(input$p, input$q)
    lapply(1:s, function(k) {
      sliderInput(
      inputId = paste0("rc", k),
      label   = paste0("rc", k, " (dim. ", k, ")"),
      min=0, max=0.95,
      value=rc_defaults[k], step=0.05)
  })
})

  # ── Simulation ─────────────────────────────────────────────────────────────
  sim_data_all <- reactive({
  src <- input$source_donnees

  if (src == "sim") {
    p <- input$p; q <- input$q
    s <- min(p, q)
    rc_vals <- sapply(1:s, function(k) {
      val <- input[[paste0("rc", k)]]
      if (is.null(val)) rc_defaults[k] else val
    })
    generate_data(
      N      = input$N,
      p      = p, q = q,
      type_x = input$type_x,
      type_y = input$type_y,
      k_x    = input$k_x,
      k_y    = input$k_y,
      rc     = rc_vals,
      rxx    = input$rxx,
      ryy    = input$ryy,
      seed   = graine())

  } else if (src == "predefini") {
    p <- input$p; q <- input$q
    s <- min(p, q)
    rc_vals <- sapply(1:s, function(k) {
      val <- input[[paste0("rc", k)]]
      if (is.null(val)) rc_defaults[k] else val
    })
    generate_data(
      N      = input$N,
      p      = p, q = q,
      type_x = input$type_x,
      type_y = input$type_y,
      k_x    = input$k_x,
      k_y    = input$k_y,
      rc     = rc_vals,
      rxx    = input$rxx,
      ryy    = input$ryy,
      seed   = graine())
  } else if (src == "tableau") {
    tab <- get_tableau()
    res <- contingency_to_dummy(tab)
    list(df      = res$df,
         X       = res$X,
         Y       = res$Y,
         names_x = colnames(res$X),
         names_y = colnames(res$Y),
         type_x  = "dummy",
         type_y  = "dummy",
         p_eff   = ncol(res$X),
         q_eff   = ncol(res$Y))

  } else {  # "reel"
  ex <- input$exemple_reel
  if (ex == "rohwer") {
    data("Rohwer", package="heplots")
    d <- Rohwer[Rohwer$group == 2, ]
    X <- as.matrix(d[, c("n","s","ns","na","ss")])
    Y <- as.matrix(d[, c("SAT","PPVT","Raven")])
    list(df=as.data.frame(cbind(X,Y)), X=X, Y=Y,
         names_x=colnames(X), names_y=colnames(Y),
         type_x="continue", type_y="continue",
         p_eff=5, q_eff=3)

  } else if (ex == "lifecycle") {
    d <- LifeCycleSavings
    X <- as.matrix(d[, c("pop15","pop75","dpi")])
    Y <- as.matrix(d[, c("sr","ddpi")])
    list(df=as.data.frame(cbind(X,Y)), X=X, Y=Y,
         names_x=colnames(X), names_y=colnames(Y),
         type_x="continue", type_y="continue",
         p_eff=3, q_eff=2)

  } else if (ex == "usarrests") {
    d <- USArrests
    X <- as.matrix(d[, c("Murder","Assault")])
    Y <- as.matrix(d[, c("UrbanPop","Rape")])
    list(df=as.data.frame(cbind(X,Y)), X=X, Y=Y,
         names_x=colnames(X), names_y=colnames(Y),
         type_x="continue", type_y="continue",
         p_eff=2, q_eff=2)

  } else if (ex == "pasec_haiti") {
    X <- as.matrix(pasec_haiti[, c("age","redouble","prescolaire",
                                    "statut_eco","ressources")])
    Y <- as.matrix(pasec_haiti[, c("score_fr","score_math","score_eveil")])
    list(df=pasec_haiti, X=X, Y=Y,
         names_x=colnames(X), names_y=colnames(Y),
         type_x="continue", type_y="continue",
         p_eff=5, q_eff=3)

  } else {  # dhs_haiti
    X <- as.matrix(dhs_haiti[, c("educ_mere","richesse","rural",
                                   "acces_eau","acces_soins")])
    Y <- as.matrix(dhs_haiti[, c("vaccination","nutrition","mortalite")])
    list(df=dhs_haiti, X=X, Y=Y,
         names_x=colnames(X), names_y=colnames(Y),
         type_x="continue", type_y="continue",
         p_eff=5, q_eff=3)
  }
}
})

  # ── Analyse canonique ───────────────────────────────────────────────────────
# ── cancor_result ────────────────────────────────────────────────────────────
cancor_result <- reactive({
  gen <- sim_data_all()
  X   <- gen$X; Y <- gen$Y
  req(is.matrix(X), is.matrix(Y), ncol(X) >= 1, ncol(Y) >= 1)
  res <- cancor(X, Y)
  Xc  <- scale(X, scale=FALSE); Yc <- scale(Y, scale=FALSE)
  U   <- Xc %*% res$xcoef
  V   <- Yc %*% res$ycoef
  list(res=res, X=X, Y=Y, U=U, V=V,
       Rxx=cor(X), Ryy=cor(Y), Rxy=cor(X,Y))
})

# ── data_summary ─────────────────────────────────────────────────────────────
output$data_summary <- renderPrint({
  gen <- sim_data_all()
  cat(sprintf("N   = %d observations\n",  nrow(gen$df)))
  cat(sprintf("p   = %d variables X\n",   gen$p_eff))
  cat(sprintf("q   = %d variables Y\n",   gen$q_eff))
  cat(sprintf("s   = %d dim. canoniques\n", min(gen$p_eff, gen$q_eff)))
  cat(sprintf("Type X : %s\n", gen$type_x))
  cat(sprintf("Type Y : %s\n", gen$type_y))
  if (input$source_donnees == "sim") {
    s <- min(gen$p_eff, gen$q_eff)
    rc_vals <- sapply(1:s, function(k) {
      val <- input[[paste0("rc", k)]]
      round(if (is.null(val)) rc_defaults[k] else val, 2)
    })
    cat(sprintf("Rc théoriques : %s\n", paste(rc_vals, collapse=", ")))
    cat(sprintf("Graine : %d\n", graine()))
  }
  cas <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)
  cat(sprintf("\nCas détecté : %s %s\n", cas$icon, cas$nom))
})

# ── data_table ───────────────────────────────────────────────────────────────
output$data_table <- renderDT({
  gen <- sim_data_all()
  df  <- gen$df
  # Arrondir seulement les colonnes numériques
  df_num <- df
  num_cols <- sapply(df, is.numeric)
  df_num[, num_cols] <- round(df[, num_cols], 3)
  datatable(head(df_num, 10),
            options=list(dom='t', pageLength=10, scrollX=TRUE),
            rownames=FALSE, class="compact stripe")
})

  # Heatmap helper
  plot_cor_heatmap <- function(mat, title) {
    df_m <- reshape2::melt(mat)
    ggplot(df_m, aes(x=Var2, y=Var1, fill=value)) +
      geom_tile(color="white") +
      geom_text(aes(label=round(value,2)), size=3.5) +
      scale_fill_gradient2(low="#DD8452", mid="white", high="#4C72B0",
                           midpoint=0, limits=c(-1,1), name="r") +
      scale_y_discrete(limits=rev) +
      labs(title=title, x=NULL, y=NULL) +
      theme_minimal(base_size=12) +
      theme(axis.text.x=element_text(angle=45, hjust=1))
  }

  output$plot_rxx <- renderPlot({
    plot_cor_heatmap(cancor_result()$Rxx, "Rxx")
  })
  output$plot_ryy <- renderPlot({
    plot_cor_heatmap(cancor_result()$Ryy, "Ryy")
  })
  output$plot_rxy <- renderPlot({
    plot_cor_heatmap(cancor_result()$Rxy, "Rxy — Corrélations inter-ensembles")
  })

output$export_data <- downloadHandler(
  filename = function() {
    paste0("cancor_data_", Sys.Date(), ".", input$export_format)
  },
  content = function(file) {
    gen <- sim_data_all()
    # Extraire seulement X et Y — pas les métadonnées
    df  <- as.data.frame(cbind(gen$X, gen$Y))
    switch(input$export_format,
      csv = write.csv(df, file, row.names=FALSE),
      dta = haven::write_dta(df, file),
      sav = haven::write_sav(df, file))
  }
)

  # ── Fonctions canoniques ────────────────────────────────────────────────────


  make_dt <- function(mat, digits=4) {
    df <- as.data.frame(round(mat, digits))
    df <- cbind(Variable=rownames(df), df)
    datatable(df, options=list(dom='t', pageLength=10),
              rownames=FALSE, class="compact stripe")
  }

  output$table_coef_x_raw <- renderDT({
  cr <- cancor_result()
  s  <- min(ncol(cr$X), ncol(cr$Y))
  mat <- cr$res$xcoef[, 1:s, drop=FALSE]
  colnames(mat) <- paste0("U", 1:s)
  rownames(mat) <- colnames(cr$X)
  make_dt(mat)
})

output$table_coef_y_raw <- renderDT({
  cr <- cancor_result()
  s  <- min(ncol(cr$X), ncol(cr$Y))
  mat <- cr$res$ycoef[, 1:s, drop=FALSE]
  colnames(mat) <- paste0("V", 1:s)
  rownames(mat) <- colnames(cr$Y)
  make_dt(mat)
})

output$table_coef_x_raw <- renderDT({
  cr <- cancor_result()
  s  <- min(ncol(cr$X), ncol(cr$Y))
  mat <- cr$res$xcoef[, 1:s, drop=FALSE]
  colnames(mat) <- paste0("U", 1:s)
  rownames(mat) <- colnames(cr$X)
  make_dt(mat)
})

output$table_coef_y_raw <- renderDT({
  cr <- cancor_result()
  s  <- min(ncol(cr$X), ncol(cr$Y))
  mat <- cr$res$ycoef[, 1:s, drop=FALSE]
  colnames(mat) <- paste0("V", 1:s)
  rownames(mat) <- colnames(cr$Y)
  make_dt(mat)
})

output$table_rc <- renderDT({
  cr <- cancor_result()
  rc <- cr$res$cor
  s  <- length(rc)
  N  <- nrow(cr$X)
  p  <- ncol(cr$X); q <- ncol(cr$Y)
  res_wilks <- tryCatch(
    p.asym(rc, N, p, q, tstat="Wilks"),
    error=function(e) NULL)
  if (!is.null(res_wilks)) {
    nr <- length(res_wilks$stat)
    df_out <- data.frame(
      Dimension  = paste0("rc", 1:nr),
      rc         = round(rc[1:nr], 4),
      `Rc²`      = round(rc[1:nr]^2, 4),
      `Wilks Λ`  = round(res_wilks$stat, 4),
      `F approx` = round(res_wilks$approx, 3),
      df1        = round(res_wilks$df1, 1),
      df2        = round(res_wilks$df2, 1),
      `p-value`  = ifelse(res_wilks$p.value < 0.001, "<0.001",
                          round(res_wilks$p.value, 4)),
      check.names=FALSE)
  } else {
    wilks <- sapply(0:(s-1), function(k) prod(1-rc[(k+1):s]^2))
    df1   <- (p-0:(s-1))*(q-0:(s-1))
    chi2  <- -(N-1-(p+q+1)/2)*log(wilks)
    pval  <- pchisq(chi2, df1, lower.tail=FALSE)
    df_out <- data.frame(
      Dimension = paste0("rc", 1:s),
      rc        = round(rc, 4),
      `Rc²`     = round(rc^2, 4),
      `χ²`      = round(chi2, 3),
      df        = df1,
      `p-value` = ifelse(pval<0.001,"<0.001",round(pval,4)),
      check.names=FALSE)
  }
  datatable(df_out, options=list(dom='t', pageLength=6),
            rownames=FALSE, class="compact stripe")
})

output$tests_wilks <- renderPrint({
  cr <- cancor_result()
  rc <- cr$res$cor
  N  <- nrow(cr$X); p <- ncol(cr$X); q <- ncol(cr$Y)
  cat("══════════════════════════════════════════════\n")
  cat("  TESTS DE SIGNIFICATION — 4 CRITÈRES\n")
  cat("══════════════════════════════════════════════\n\n")
  for (tstat in c("Wilks","Hotelling","Pillai","Roy")) {
    res <- tryCatch(p.asym(rc, N, p, q, tstat=tstat), error=function(e) NULL)
    if (is.null(res)) next
    nr <- length(res$stat)
    cat(sprintf("── %s ──────────────────────────────────\n", tstat))
    cat(sprintf("  %-6s  %8s  %8s  %6s  %6s  %s\n",
                "Dim","stat","F","df1","df2","p-value"))
    for (i in 1:nr) {
      pv  <- res$p.value[i]
      sig <- ifelse(is.na(pv),"",
             ifelse(pv<0.001,"***",ifelse(pv<0.01,"**",
             ifelse(pv<0.05,"*","ns"))))
      cat(sprintf("  %-6s  %8.4f  %8.3f  %6.1f  %6.1f  %s %s\n",
                  paste0("rc",i), res$stat[i], res$approx[i],
                  res$df1[i], res$df2[i],
                  ifelse(is.na(pv),"NA",
                    ifelse(pv<0.001,"<0.001",round(pv,4))), sig))
    }
    cat("\n")
  }
})

output$redundancy_output <- renderPrint({
  ld  <- get_redundancy()
  cr  <- cancor_result()
  rc  <- cr$res$cor
  s   <- min(ncol(cr$X), ncol(cr$Y))
  gen <- sim_data_all()
  cas <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)

  cat("══════════════════════════════════════════════\n")
  cat("  INDICES DE REDONDANCE\n")
  cat(sprintf("  Cas : %s\n", cas$nom))
  cat("══════════════════════════════════════════════\n\n")

  # Tableau standard
  cat(sprintf("  %-6s  %8s  %8s  %8s  %8s  %8s\n",
              "Dim","Rc²","Ad(X)","Rd(X|Y)","Ad(Y)","Rd(Y|X)"))
  cat("  ──────────────────────────────────────────\n")
  for (k in 1:s) {
    cat(sprintf("  %-6s  %8.4f  %8.4f  %8.4f  %8.4f  %8.4f\n",
                paste0("rc",k), rc[k]^2,
                ld$ve_x[k], ld$rd_x[k],
                ld$ve_y[k], ld$rd_y[k]))
  }
  cat("  ──────────────────────────────────────────\n")
  cat(sprintf("  %-6s  %8s  %8.4f  %8.4f  %8.4f  %8.4f\n",
              "Total","",
              sum(ld$ve_x), ld$sl_x,
              sum(ld$ve_y), ld$sl_y))

  # Interprétation adaptée au cas
  cat("\n  Indice de Stewart-Love :\n")
  cat(sprintf("    Rd(Y|X) = %.4f\n", ld$sl_y))

  switch(cas$nom,
    "Corrélation de Pearson" = {
      cat(sprintf("\n  r² = %.4f → les deux variables partagent\n", rc[1]^2))
      cat(sprintf("  %.1f%% de variance commune.\n", rc[1]^2*100))
    },
    "Régression multiple" = {
      cat(sprintf("\n  R² = %.4f → le modèle explique %.1f%%\n",
                  rc[1]^2, rc[1]^2*100))
      cat("  de la variance de Y.\n")
    },
    "Corrélation point-bisériale" = {
      cat(sprintf("\n  r²_pb = %.4f → %.1f%% de variance commune\n",
                  rc[1]^2, rc[1]^2*100))
      cat("  entre la variable continue et la dichotomique.\n")
    },
    "Régression logistique" = {
      cat(sprintf("\n  R²_CS = Rc₁² = %.4f (Cox-Snell)\n", rc[1]^2))
      cat("  Mesure la proportion de variance expliquée\n")
      cat("  par le modèle logistique.\n")
    },
    "Analyse discriminante / MANOVA" = {
      cat(sprintf("\n  η² (rapport de corrélation) = Rc₁² = %.4f\n", rc[1]^2))
      cat(sprintf("  → %.1f%% de la variance des variables X\n", rc[1]^2*100))
      cat("  est expliquée par l'appartenance aux groupes.\n")
    },
    "Analyse des correspondances (approx.)" = {
      cat(sprintf("\n  Inertie totale ≈ ΣRc²_k = %.4f\n", sum(rc^2)))
      cat("  Proportion expliquée par dim 1 : ")
      cat(sprintf("%.1f%%\n", rc[1]^2/sum(rc^2)*100))
    },
    {
      # Cas général
      niv <- if (ld$sl_y < 0.10) "faible"
             else if (ld$sl_y < 0.30) "modérée"
             else "forte"
      cat(sprintf("\n  Redondance %s (%.1f%%).\n", niv, ld$sl_y*100))
    }
  )
})

  output$table_coef_x_std <- renderDT({ make_dt(get_std_coef()$x) })
  output$table_coef_y_std <- renderDT({ make_dt(get_std_coef()$y) })


  # ── Structure canonique ─────────────────────────────────────────────────────
get_std_coef <- function() {
  cr <- cancor_result()
  p  <- ncol(cr$X); q <- ncol(cr$Y); s <- min(p, q)
  sdX <- apply(cr$X, 2, sd); sdY <- apply(cr$Y, 2, sd)
  sdX[sdX == 0] <- 1; sdY[sdY == 0] <- 1

  # diag() sur un scalaire retourne une matrice 1x1 — forcer matrix
  DX <- if (length(sdX) == 1) matrix(sdX) else diag(sdX)
  DY <- if (length(sdY) == 1) matrix(sdY) else diag(sdY)

  coef_x_std <- DX %*% cr$res$xcoef[, 1:s, drop=FALSE]
  coef_y_std <- DY %*% cr$res$ycoef[, 1:s, drop=FALSE]
  rownames(coef_x_std) <- colnames(cr$X)
  rownames(coef_y_std) <- colnames(cr$Y)
  colnames(coef_x_std) <- paste0("U", 1:s)
  colnames(coef_y_std) <- paste0("V", 1:s)
  list(x=coef_x_std, y=coef_y_std,
       x_raw=cr$res$xcoef[, 1:s, drop=FALSE],
       y_raw=cr$res$ycoef[, 1:s, drop=FALSE])
}

get_loadings <- function() {
  cr <- cancor_result()
  p  <- ncol(cr$X); q <- ncol(cr$Y); s <- min(p, q)
  U  <- cr$U[, 1:s, drop=FALSE]
  V  <- cr$V[, 1:s, drop=FALSE]
  Xc <- scale(cr$X); Yc <- scale(cr$Y)
  load_x  <- cor(Xc, U);  load_y  <- cor(Yc, V)
  cross_x <- cor(Xc, V);  cross_y <- cor(Yc, U)
  colnames(load_x)  <- paste0("U", 1:s)
  colnames(load_y)  <- paste0("V", 1:s)
  colnames(cross_x) <- paste0("V", 1:s)
  colnames(cross_y) <- paste0("U", 1:s)
  list(lx=load_x, ly=load_y, cx=cross_x, cy=cross_y)
}

  output$table_load_x  <- renderDT({ make_dt(get_loadings()$lx) })
  output$table_load_y  <- renderDT({ make_dt(get_loadings()$ly) })
  output$table_cross_x <- renderDT({ make_dt(get_loadings()$cx) })
  output$table_cross_y <- renderDT({ make_dt(get_loadings()$cy) })

output$plot_loadings <- renderPlot({
  ld <- get_loadings()
  cr <- cancor_result()
  s  <- min(ncol(cr$X), ncol(cr$Y))

  lx <- as.data.frame(ld$lx)
  lx$Variable <- rownames(ld$lx); lx$Ensemble <- "X"

  ly <- as.data.frame(ld$ly)
  # Uniformiser les noms de colonnes avant rbind
  names(lx)[1:s] <- paste0("Dim", 1:s)
  names(ly)[1:s] <- paste0("Dim", 1:s)
  ly$Variable <- rownames(ld$ly); ly$Ensemble <- "Y"

  df_all  <- rbind(lx, ly)
  df_long <- pivot_longer(df_all, cols=paste0("Dim", 1:s),
                          names_to="Dim", values_to="Loading")

  ggplot(df_long, aes(x=Dim, y=Variable, fill=Loading)) +
    geom_tile(color="white") +
    geom_text(aes(label=round(Loading, 2)), size=3.5) +
    scale_fill_gradient2(low="#DD8452", mid="white", high="#4C72B0",
                         midpoint=0, limits=c(-1,1)) +
    facet_wrap(~Ensemble, scales="free_y") +
    labs(title="Heatmap des loadings canoniques", x=NULL, y=NULL) +
    theme_minimal(base_size=12)
})

  # ── Redondance ──────────────────────────────────────────────────────────────
  get_redundancy <- function() {
    ld <- get_loadings()
    cr <- cancor_result()
    rc <- cr$res$cor
    s  <- min(input$p, input$q)
    # Adéquacité
    ve_x <- colMeans(ld$lx^2)
    ve_y <- colMeans(ld$ly^2)
    # Redondance
    rd_x <- ve_x * rc[1:s]^2
    rd_y <- ve_y * rc[1:s]^2
    list(ve_x=ve_x, ve_y=ve_y, rd_x=rd_x, rd_y=rd_y,
         sl_x=sum(rd_x), sl_y=sum(rd_y))
  }

  output$redundancy_output <- renderPrint({
    rd <- get_redundancy()
    cr <- cancor_result()
    rc <- cr$res$cor
    s  <- min(input$p, input$q)
    cat("══════════════════════════════════════════════\n")
    cat("  INDICES DE REDONDANCE\n")
    cat("══════════════════════════════════════════════\n\n")
    cat(sprintf("  %-6s  %8s  %8s  %8s  %8s  %8s\n",
                "Dim","Rc²","Ad(X)","Rd(X|Y)","Ad(Y)","Rd(Y|X)"))
    cat("  ──────────────────────────────────────────\n")
    for (k in 1:s) {
      cat(sprintf("  %-6s  %8.4f  %8.4f  %8.4f  %8.4f  %8.4f\n",
                  paste0("rc",k), rc[k]^2,
                  rd$ve_x[k], rd$rd_x[k],
                  rd$ve_y[k], rd$rd_y[k]))
    }
    cat("  ──────────────────────────────────────────\n")
    cat(sprintf("  %-6s  %8s  %8.4f  %8.4f  %8.4f  %8.4f\n",
                "Total","",
                sum(rd$ve_x), rd$sl_x,
                sum(rd$ve_y), rd$sl_y))
    cat("\n  Indice de Stewart-Love :\n")
    cat(sprintf("    Rd(X|Y) = %.4f  (X expliqué par Y)\n", rd$sl_x))
    cat(sprintf("    Rd(Y|X) = %.4f  (Y expliqué par X)\n", rd$sl_y))
  })

  output$plot_redundancy <- renderPlot({
    rd <- get_redundancy()
    s  <- min(input$p, input$q)
    df_p <- data.frame(
      Dim     = rep(paste0("rc",1:s), 4),
      Type    = rep(c("Ad(X)","Rd(X|Y)","Ad(Y)","Rd(Y|X)"), each=s),
      Valeur  = c(rd$ve_x, rd$rd_x, rd$ve_y, rd$rd_y),
      Ensemble= rep(c("X","X","Y","Y"), each=s))
    df_p$Type <- factor(df_p$Type,
                        levels=c("Ad(X)","Rd(X|Y)","Ad(Y)","Rd(Y|X)"))
    ggplot(df_p, aes(x=Dim, y=Valeur, fill=Type)) +
      geom_col(position="dodge", alpha=0.8) +
      scale_fill_manual(values=c("#4C72B0","#93B7D8","#DD8452","#EBB98A")) +
      scale_y_continuous(labels=scales::percent) +
      labs(title="Adéquacité et redondance par dimension",
           x=NULL, y="Proportion", fill=NULL) +
      theme_minimal(base_size=12) + theme(legend.position="bottom")
  })

  # ── Graphiques ──────────────────────────────────────────────────────────────
output$plots_uv_extra <- renderUI({
  cr  <- cancor_result()
  rc  <- cr$res$cor
  N   <- nrow(cr$X); p <- ncol(cr$X); q <- ncol(cr$Y)
  res <- tryCatch(p.asym(rc, N, p, q, tstat="Wilks"), error=function(e) NULL)
  if (is.null(res)) return(NULL)
  # Dimensions significatives au-delà de 2
  sig <- which(res$p.value < 0.05)
  dims_extra <- sig[sig > 2]
  if (length(dims_extra) == 0) return(NULL)
  # Générer une paire de plots par dimension
  plot_list <- lapply(dims_extra, function(k) {
    pid <- paste0("plot_uv", k)
    column(6, card(
      card_header(sprintf("Scores U%d vs V%d", k, k)),
      plotOutput(pid, height="300px")))
  })
  do.call(fluidRow, plot_list)
})

# Outputs dynamiques pour dimensions 3+
observe({
  cr  <- cancor_result()
  rc  <- cr$res$cor
  s   <- length(rc)
  for (k in 3:min(s, 6)) {
    local({
      kk <- k
      output[[paste0("plot_uv", kk)]] <- renderPlot({
        cr  <- cancor_result(); req(ncol(cr$U) >= kk)
        df_uv <- data.frame(U=cr$U[,kk], V=cr$V[,kk])
        ggplot(df_uv, aes(x=U, y=V)) +
          geom_point(alpha=0.5, color=grp_colors[kk], size=2) +
          geom_smooth(method="lm", se=TRUE, color="#C44E52",
                      fill="#C44E52", alpha=0.2, linewidth=1) +
          labs(title=sprintf("Scores canoniques — Dim %d (Rc%d = %.3f)",
                             kk, kk, cr$res$cor[kk]),
               x=sprintf("U%d", kk), y=sprintf("V%d", kk)) +
          theme_minimal(base_size=12)
      })
    })
  }
})

# ── Scores canoniques U vs V ─────────────────────────────────────────────────
output$plot_uv1 <- renderPlot({
  cr <- cancor_result(); req(ncol(cr$U) >= 1)
  df_uv <- data.frame(U1=cr$U[,1], V1=cr$V[,1])
  rc1   <- round(cr$res$cor[1], 3)
  ggplot(df_uv, aes(x=U1, y=V1)) +
    geom_point(alpha=0.5, color="#4C72B0", size=2) +
    geom_smooth(method="lm", se=TRUE, color="#DD8452",
                fill="#DD8452", alpha=0.2, linewidth=1) +
    labs(title=sprintf("Scores canoniques — Dimension 1  (Rc₁ = %s)", rc1),
         subtitle=sprintf("Rc₁² = %.3f : %.1f%% de variance partagée",
                          rc1^2, rc1^2*100),
         x="U₁ (scores X)", y="V₁ (scores Y)") +
    theme_minimal(base_size=12)
})

output$plot_uv2 <- renderPlot({
  cr <- cancor_result()
  req(ncol(cr$U) >= 2, ncol(cr$V) >= 2)
  df_uv <- data.frame(U2=cr$U[,2], V2=cr$V[,2])
  rc2   <- round(cr$res$cor[2], 3)
  ggplot(df_uv, aes(x=U2, y=V2)) +
    geom_point(alpha=0.5, color="#55A868", size=2) +
    geom_smooth(method="lm", se=TRUE, color="#C44E52",
                fill="#C44E52", alpha=0.2, linewidth=1) +
    labs(title=sprintf("Scores canoniques — Dimension 2  (Rc₂ = %s)", rc2),
         subtitle=sprintf("Rc₂² = %.3f : %.1f%% de variance partagée",
                          rc2^2, rc2^2*100),
         x="U₂ (scores X)", y="V₂ (scores Y)") +
    theme_minimal(base_size=12)
})

# ── Dimensions supplémentaires (3 à 6) ──────────────────────────────────────
output$plots_uv_extra <- renderUI({
  cr  <- cancor_result()
  rc  <- cr$res$cor
  s   <- length(rc)
  req(s >= 3)
  N   <- nrow(cr$X); p <- ncol(cr$X); q <- ncol(cr$Y)

  # Identifier les dimensions significatives au-delà de 2
  res_w <- tryCatch(
    p.asym(rc, N, p, q, tstat="Wilks"),
    error=function(e) NULL)

  # Si pas de test disponible, montrer toutes les dims > 2
  if (!is.null(res_w)) {
    dims_extra <- which(res_w$p.value < 0.05 & seq_along(res_w$p.value) > 2)
  } else {
    dims_extra <- 3:s
  }

  if (length(dims_extra) == 0) return(NULL)

  # Générer les paires de plots
  pairs <- split(dims_extra, ceiling(seq_along(dims_extra)/2))
  rows  <- lapply(pairs, function(ks) {
    cols <- lapply(ks, function(k) {
      column(6, card(
        card_header(sprintf("Scores U%d vs V%d", k, k)),
        plotOutput(paste0("plot_uv", k), height="300px")))
    })
    tagList(do.call(fluidRow, cols), br())
  })
  do.call(tagList, rows)
})

# ── Outputs dynamiques pour dimensions 3 à 6 ─────────────────────────────────
observe({
  cr <- cancor_result()
  s  <- length(cr$res$cor)
  for (k in 3:min(s, 6)) {
    local({
      kk <- k
      output[[paste0("plot_uv", kk)]] <- renderPlot({
        cr  <- cancor_result()
        req(ncol(cr$U) >= kk, ncol(cr$V) >= kk)
        rck <- round(cr$res$cor[kk], 3)
        df_uv <- data.frame(U=cr$U[,kk], V=cr$V[,kk])
        ggplot(df_uv, aes(x=U, y=V)) +
          geom_point(alpha=0.5, color=grp_colors[kk], size=2) +
          geom_smooth(method="lm", se=TRUE, color="#C44E52",
                      fill="#C44E52", alpha=0.2, linewidth=1) +
          labs(title  = sprintf("Scores canoniques — Dim %d  (Rc%d = %s)",
                                kk, kk, rck),
               subtitle = sprintf("Rc%d² = %.3f : %.1f%% de variance partagée",
                                  kk, rck^2, rck^2*100),
               x = sprintf("U%d (scores X)", kk),
               y = sprintf("V%d (scores Y)", kk)) +
          theme_minimal(base_size=12)
      })
    })
  }
})

# ── Biplot corrigé ────────────────────────────────────────────────────────────
output$plot_biplot <- renderPlot({
  cr  <- cancor_result()
  ld  <- get_loadings()
  s   <- min(ncol(cr$X), ncol(cr$Y))
  req(s >= 1)

  # Scores des individus (U1, U2)
  scores <- data.frame(
    U1 = cr$U[, 1],
    U2 = if (s >= 2) cr$U[, 2] else rep(0, nrow(cr$U)))

  # Loadings pour les flèches (dim 1 et 2)
  lx <- ld$lx[, 1:min(2,s), drop=FALSE]
  ly <- ld$ly[, 1:min(2,s), drop=FALSE]

  df_x <- data.frame(
    V1  = lx[, 1],
    V2  = if (ncol(lx) > 1) lx[, 2] else rep(0, nrow(lx)),
    var = rownames(lx), ens="X")
  df_y <- data.frame(
    V1  = ly[, 1],
    V2  = if (ncol(ly) > 1) ly[, 2] else rep(0, nrow(ly)),
    var = rownames(ly), ens="Y")
  arr <- rbind(df_x, df_y)

  # Mise à l'échelle des flèches
  sc <- 0.7 / max(abs(c(lx, ly)))

  ggplot() +
    # Individus
    geom_point(data=scores, aes(x=U1, y=U2),
               alpha=0.35, size=1.5, color="gray50") +
    # Flèches variables
    geom_segment(data=arr,
                 aes(x=0, y=0, xend=V1*sc, yend=V2*sc, color=ens),
                 arrow=arrow(length=unit(0.2,"cm")), linewidth=0.9) +
    geom_label(data=arr,
               aes(x=V1*sc*1.15, y=V2*sc*1.15, label=var, color=ens),
               size=3.5, fill="white", label.size=0.2) +
    scale_color_manual(values=c(X="#4C72B0", Y="#DD8452"), name="Ensemble") +
    geom_hline(yintercept=0, linetype="dashed", color="gray80") +
    geom_vline(xintercept=0, linetype="dashed", color="gray80") +
    labs(title="Biplot canonique",
         subtitle="Points = individus (scores U₁,U₂) | Flèches = loadings",
         x="Dimension 1", y="Dimension 2") +
    theme_minimal(base_size=12) +
    theme(legend.position="bottom")
})

# ── Cercle des corrélations ─────────────────────────────────────────────────
output$plot_cercle <- renderPlot({
  cr <- cancor_result()
  ld <- get_loadings()
  s  <- min(ncol(cr$X), ncol(cr$Y))
  req(s >= 1)

  d1 <- suppressWarnings(as.integer(input$biplot_dim1)); if (is.na(d1)) d1 <- 1
  d2 <- suppressWarnings(as.integer(input$biplot_dim2)); if (is.na(d2)) d2 <- 2
  d1 <- min(max(d1, 1), s); d2 <- min(max(d2, 1), s)
  if (d2 == d1) d2 <- if (d1 < s) d1 + 1 else max(1, d1 - 1)

  lx <- ld$lx; ly <- ld$ly
  df <- rbind(
    data.frame(x=lx[, d1], y=lx[, d2], var=rownames(lx), ens="X"),
    data.frame(x=ly[, d1], y=ly[, d2], var=rownames(ly), ens="Y"))

  th    <- seq(0, 2*pi, length.out=200)
  circ1 <- data.frame(x=cos(th),      y=sin(th))
  circ3 <- data.frame(x=0.30*cos(th), y=0.30*sin(th))

  ggplot() +
    geom_path(data=circ1, aes(x, y), color="gray50", linewidth=0.7) +
    geom_path(data=circ3, aes(x, y), color="gray75",
              linetype="dashed", linewidth=0.5) +
    geom_hline(yintercept=0, color="gray85") +
    geom_vline(xintercept=0, color="gray85") +
    geom_segment(data=df, aes(x=0, y=0, xend=x, yend=y, color=ens),
                 arrow=arrow(length=unit(0.2, "cm")), linewidth=0.9) +
    geom_text(data=df, aes(x=x*1.08, y=y*1.08, label=var, color=ens),
              size=3.6) +
    scale_color_manual(values=c(X="#4C72B0", Y="#DD8452"), name="Ensemble") +
    coord_equal(xlim=c(-1.15, 1.15), ylim=c(-1.15, 1.15)) +
    labs(title="Cercle des corrélations",
         subtitle=sprintf("Coefficients de structure — dimensions %d et %d | cercle pointillé : seuil 0,30",
                          d1, d2),
         x=sprintf("Dimension %d", d1), y=sprintf("Dimension %d", d2)) +
    theme_minimal(base_size=12) +
    theme(legend.position="bottom")
})

# ── Scores U_k vs V_k avec sélection de dimension ────────────────────────────
output$plot_uv <- renderPlot({
  cr  <- cancor_result()
  rc  <- cr$res$cor
  k   <- as.integer(input$dim_uv)
  req(k <= length(rc), ncol(cr$U) >= k, ncol(cr$V) >= k)

  rck   <- round(rc[k], 3)
  df_uv <- data.frame(U=cr$U[, k], V=cr$V[, k])

  ggplot(df_uv, aes(x=U, y=V)) +
    geom_point(alpha=0.5, color=grp_colors[k], size=2) +
    geom_smooth(method="lm", se=TRUE, color="#C44E52",
                fill="#C44E52", alpha=0.2, linewidth=1) +
    labs(title   = sprintf("Scores canoniques — Dimension %d  (Rc%d = %s)",
                           k, k, rck),
         subtitle = sprintf("Rc%d² = %.3f : %.1f%% de variance partagée",
                            k, rck^2, rck^2*100),
         x = sprintf("U%d (scores X)", k),
         y = sprintf("V%d (scores Y)", k)) +
    theme_minimal(base_size=12)
})

# ── Mettre à jour les choix de dimensions disponibles ────────────────────────
observe({
  cr <- cancor_result()
  s  <- length(cr$res$cor)
  choices <- setNames(1:s, paste("Dim", 1:s,
                                  sprintf("(rc=%.3f)", cr$res$cor)))
  updateSelectInput(session, "dim_uv", choices=choices, selected=1)
})

  # ── Syntaxe ─────────────────────────────────────────────────────────────────
  syntax_text <- reactive({
  fname <- paste0("cancor_data_", Sys.Date())
  gen   <- sim_data_all()
  cas   <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)
  p     <- gen$p_eff; q <- gen$q_eff
  xvars <- colnames(gen$X); yvars <- colnames(gen$Y)

  # Chargement selon format
  r_load <- switch(input$export_format,
    csv = paste0('df <- read.csv("', fname, '.csv")\n'),
    dta = paste0('df <- haven::read_dta("', fname, '.dta")\n'),
    sav = paste0('df <- haven::read_sav("', fname, '.sav")\n'))
  stata_load <- switch(input$export_format,
    csv = paste0('import delimited "', fname, '.csv", clear varnames(1)\n'),
    dta = paste0('use "', fname, '.dta", clear\n'),
    sav = paste0('* Convertir .sav en .dta avant import.\n* use "',fname,'.dta", clear\n'))

  params_r  <- sprintf(
    "# Cas detecte : %s", cas$nom)
  params_st <- sub("^# ", "* ", params_r)

  # ── Générer selon le cas ──────────────────────────────────────────────────
  switch(input$syntax_logiciel,

    r = switch(cas$nom,

      "Corrélation de Pearson" = paste0(
        "# Correlation de Pearson — equivalent CANCOR avec p=1, q=1\n",
        params_r, "\n\n",
        "# Chargement\n", r_load, "\n",
        "# Correlation de Pearson\n",
        sprintf('res <- cor.test(df$%s, df$%s)\n', xvars[1], yvars[1]),
        "print(res)\n",
        "cat('r =', res$estimate, '\\n')\n",
        "cat('r2 =', res$estimate^2, '(= rc1 de CANCOR)\\n')\n\n",
        "# Verification via CANCOR\n",
        sprintf('X <- as.matrix(df[,"%s"])\n', xvars[1]),
        sprintf('Y <- as.matrix(df[,"%s"])\n', yvars[1]),
        "cc <- cancor(X, Y)\n",
        "cat('rc1 CANCOR =', cc$cor[1], '(doit egal r)\\n')\n"
      ),

      "Régression multiple" = paste0(
        "# Regression multiple — equivalent CANCOR avec q=1\n",
        params_r, "\n\n",
        "# Chargement\n", r_load, "\n",
        "# Regression multiple\n",
        sprintf('Y <- df$%s\n', yvars[1]),
        sprintf('X <- df[, c("%s")]\n',
                paste(xvars, collapse='","')),
        "mod <- lm(Y ~ ., data=X)\n",
        "sm  <- summary(mod)\n",
        "cat('R  =', sqrt(sm$r.squared), '(= rc1 de CANCOR)\\n')\n",
        "cat('R2 =', sm$r.squared, '(= rc1² de CANCOR)\\n')\n",
        "print(sm)\n\n",
        "# Verification via CANCOR\n",
        "cc <- cancor(as.matrix(X), as.matrix(Y))\n",
        "cat('rc1 CANCOR =', cc$cor[1], '(doit egal R)\\n')\n"
      ),

      "Corrélation point-bisériale" = paste0(
        "# Correlation point-biseriale — equivalent CANCOR avec p=1, q=1 dich.\n",
        params_r, "\n\n",
        "# Chargement\n", r_load, "\n",
        sprintf('X <- df$%s  # variable continue\n', xvars[1]),
        sprintf('Y <- df$%s  # variable dichotomique (0/1)\n', yvars[1]),
        "res <- cor.test(X, Y)\n",
        "cat('r_pb =', res$estimate, '(= rc1 de CANCOR)\\n')\n",
        "print(res)\n\n",
        "# Verification via CANCOR\n",
        "cc <- cancor(as.matrix(X), as.matrix(Y))\n",
        "cat('rc1 CANCOR =', cc$cor[1], '(doit egal r_pb)\\n')\n"
      ),

      "Régression logistique" = paste0(
        "# Regression logistique — equivalent CANCOR avec q=1 dichotomique\n",
        params_r, "\n\n",
        "# Chargement\n", r_load, "\n",
        sprintf('Y <- df$%s  # variable dichotomique (0/1)\n', yvars[1]),
        sprintf('X <- df[, c("%s")]\n', paste(xvars, collapse='","')),
        "mod <- glm(Y ~ ., data=X, family=binomial)\n",
        "sm  <- summary(mod)\n",
        "# R² de Cox-Snell = rc1² de CANCOR\n",
        "L0     <- logLik(glm(Y ~ 1, family=binomial))\n",
        "L1     <- logLik(mod)\n",
        "N      <- length(Y)\n",
        "R2_cs  <- 1 - exp((2/N)*(as.numeric(L0)-as.numeric(L1)))\n",
        "R2_nag <- R2_cs / (1 - exp((2/N)*as.numeric(L0)))\n",
        "cat('R² Cox-Snell  =', R2_cs,  '(≈ rc1² de CANCOR)\\n')\n",
        "cat('R² Nagelkerke =', R2_nag, '\\n')\n",
        "print(sm)\n\n",
        "# Verification via CANCOR\n",
        "cc <- cancor(as.matrix(X), as.matrix(Y))\n",
        "cat('rc1² CANCOR =', cc$cor[1]^2, '(doit ≈ R² Cox-Snell)\\n')\n"
      ),

      "Analyse discriminante / MANOVA" = paste0(
        "# AFD et MANOVA — equivalent CANCOR avec Y = dummy groupe\n",
        params_r, "\n\n",
        "library(MASS)\n\n",
        "# Chargement\n", r_load, "\n",
        sprintf('X <- df[, c("%s")]\n', paste(xvars, collapse='","')),
        "# Reconstruire la variable groupe depuis les dummy Y\n",
        sprintf('Y_dummy <- df[, c("%s")]\n', paste(yvars, collapse='","')),
        "groupe <- rep(1, nrow(df))\n",
        sprintf("for (m in 1:%d) groupe[Y_dummy[,m]==1] <- m+1\n", q),
        "groupe <- factor(groupe)\n\n",
        "# MANOVA\n",
        "mod_manova <- manova(as.matrix(X) ~ groupe)\n",
        "summary(mod_manova, test='Wilks')  # Wilks L identique a CANCOR\n\n",
        "# AFD\n",
        "mod_lda <- lda(groupe ~ ., data=as.data.frame(X))\n",
        "print(mod_lda)\n",
        "plot(mod_lda)  # Separation des groupes\n\n",
        "# Verification via CANCOR\n",
        "cc <- cancor(as.matrix(X), as.matrix(Y_dummy))\n",
        "cat('Wilks L CANCOR =', prod(1-cc$cor^2), '\\n')\n",
        "cat('(doit egal Wilks L de MANOVA)\\n')\n"
      ),

      "Analyse des correspondances (approx.)" = paste0(
        "# Analyse des correspondances via CANCOR\n",
        params_r, "\n\n",
        "library(ca)  # install.packages('ca')\n\n",
        "# Chargement\n", r_load, "\n",
        "# Reconstruire le tableau de contingence depuis les dummy\n",
        sprintf('X_dummy <- df[, c("%s")]\n', paste(xvars, collapse='","')),
        sprintf('Y_dummy <- df[, c("%s")]\n', paste(yvars, collapse='","')),
        sprintf("grp_x <- rep(1,nrow(df)); for(m in 1:%d) grp_x[X_dummy[,m]==1] <- m+1\n", p),
        sprintf("grp_y <- rep(1,nrow(df)); for(m in 1:%d) grp_y[Y_dummy[,m]==1] <- m+1\n", q),
        "tab <- table(grp_x, grp_y)\n",
        "print(tab)\n\n",
        "# Analyse des correspondances\n",
        "mod_ca <- ca(tab)\n",
        "print(mod_ca)\n",
        "plot(mod_ca)  # Biplot des correspondances\n\n",
        "# Verification via CANCOR\n",
        "cc <- cancor(as.matrix(X_dummy), as.matrix(Y_dummy))\n",
        "cat('rc CANCOR :', round(cc$cor,4), '\\n')\n",
        "cat('val. sing. ca :', round(mod_ca$sv,4), '(approx. egales)\\n')\n"
      ),

      # Cas général CANCOR
      paste0(
        "# CANCOR avec R (CCA)\n",
        params_r, "\n\n",
        "library(CCA)\nlibrary(CCP)\n\n",
        "# Chargement\n", r_load, "\n",
        sprintf('X <- as.matrix(df[, c("%s")])\n', paste(xvars, collapse='","')),
        sprintf('Y <- as.matrix(df[, c("%s")])\n', paste(yvars, collapse='","')),
        "\n# CANCOR de base\n",
        "res <- cancor(X, Y)\n",
        "res$cor          # Correlations canoniques\n\n",
        "# Analyse complete\n",
        "res_cca <- cc(X, Y)\n",
        "s_cca   <- comput(X, Y, res_cca)\n",
        "s_cca$corr.X.xscores  # Loadings X\n",
        "s_cca$corr.Y.yscores  # Loadings Y\n\n",
        "# Tests\n",
        "p.asym(res$cor, nrow(X), ncol(X), ncol(Y), tstat='Wilks')\n\n",
        "# Redondance\n",
        "ve_x <- colMeans(s_cca$corr.X.xscores^2)\n",
        "ve_y <- colMeans(s_cca$corr.Y.yscores^2)\n",
        "rd_y <- ve_y * res$cor^2\n",
        "cat('Stewart-Love Rd(Y|X) =', sum(rd_y), '\\n')\n"
      )
    ), # fin switch cas R

    stata = switch(cas$nom,

      "Corrélation de Pearson" = paste0(
        "* Correlation de Pearson.\n",
        params_st, "\n\n",
        stata_load, "\n",
        sprintf("correlate %s %s\n\n", tolower(xvars[1]), tolower(yvars[1])),
        "* Ou avec test de signification :\n",
        sprintf("pwcorr %s %s, sig\n\n", tolower(xvars[1]), tolower(yvars[1])),
        "* Verification via CANCOR :\n",
        sprintf("canon (%s) (%s)\n", tolower(xvars[1]), tolower(yvars[1]))
      ),

      "Régression multiple" = paste0(
        "* Regression multiple.\n",
        params_st, "\n\n",
        stata_load, "\n",
        sprintf("regress %s %s\n\n",
                tolower(yvars[1]),
                paste(tolower(xvars), collapse=" ")),
        "* R = rc1 de CANCOR, R² = rc1²\n\n",
        "* Verification via CANCOR :\n",
        sprintf("canon (%s) (%s)\n",
                paste(tolower(xvars), collapse=" "),
                tolower(yvars[1]))
      ),

      "Corrélation point-bisériale" = paste0(
        "* Correlation point-biseriale.\n",
        params_st, "\n\n",
        stata_load, "\n",
        sprintf("correlate %s %s\n", tolower(xvars[1]), tolower(yvars[1])),
        sprintf("pwcorr %s %s, sig\n\n", tolower(xvars[1]), tolower(yvars[1])),
        "* Verification via CANCOR :\n",
        sprintf("canon (%s) (%s)\n", tolower(xvars[1]), tolower(yvars[1]))
      ),

      "Régression logistique" = paste0(
        "* Regression logistique.\n",
        params_st, "\n\n",
        stata_load, "\n",
        sprintf("logistic %s %s\n\n",
                tolower(yvars[1]),
                paste(tolower(xvars), collapse=" ")),
        "* R² de Cox-Snell ≈ rc1² de CANCOR\n",
        "fitstat, saving(m1)\n\n",
        "* Verification via CANCOR :\n",
        sprintf("canon (%s) (%s)\n",
                paste(tolower(xvars), collapse=" "),
                tolower(yvars[1]))
      ),

      "Analyse discriminante / MANOVA" = paste0(
        "* AFD et MANOVA.\n",
        params_st, "\n\n",
        stata_load, "\n",
        "* Reconstruire la variable groupe :\n",
        sprintf("gen groupe = 1\n"),
        paste(sapply(1:q, function(m)
          sprintf("replace groupe = %d if %s == 1", m+1, tolower(yvars[m]))),
          collapse="\n"), "\n\n",
        "* MANOVA (Wilks L identique a CANCOR) :\n",
        sprintf("manova %s = i.groupe\n\n",
                paste(tolower(xvars), collapse=" ")),
        "* AFD :\n",
        sprintf("discrim lda %s, group(groupe)\n\n",
                paste(tolower(xvars), collapse=" ")),
        "* Verification via CANCOR :\n",
        sprintf("canon (%s) (%s)\n",
                paste(tolower(xvars), collapse=" "),
                paste(tolower(yvars), collapse=" "))
      ),

      "Analyse des correspondances (approx.)" = paste0(
        "* Analyse des correspondances.\n",
        params_st, "\n\n",
        stata_load, "\n",
        "* Reconstruire le tableau de contingence :\n",
        sprintf("gen grp_x = 1\n"),
        paste(sapply(1:p, function(m)
          sprintf("replace grp_x = %d if %s == 1", m+1, tolower(xvars[m]))),
          collapse="\n"), "\n",
        sprintf("gen grp_y = 1\n"),
        paste(sapply(1:q, function(m)
          sprintf("replace grp_y = %d if %s == 1", m+1, tolower(yvars[m]))),
          collapse="\n"), "\n\n",
        "* Tableau de contingence :\n",
        "tab grp_x grp_y\n\n",
        "* Analyse des correspondances :\n",
        "ca grp_x grp_y\n\n",
        "* Verification via CANCOR :\n",
        sprintf("canon (%s) (%s)\n",
                paste(tolower(xvars), collapse=" "),
                paste(tolower(yvars), collapse=" "))
      ),

      # Cas général
      paste0(
        "* CANCOR avec Stata (canon).\n",
        params_st, "\n\n",
        stata_load, "\n",
        sprintf("canon (%s) (%s)\n\n",
                paste(tolower(xvars), collapse=" "),
                paste(tolower(yvars), collapse=" ")),
        "* Tests :\n",
        sprintf("canon (%s) (%s), test\n\n",
                paste(tolower(xvars), collapse=" "),
                paste(tolower(yvars), collapse=" ")),
        "* Coefficients standardises :\n",
        sprintf("canon (%s) (%s), stdcoef\n\n",
                paste(tolower(xvars), collapse=" "),
                paste(tolower(yvars), collapse=" ")),
        "* Structure canonique :\n",
        sprintf("canon (%s) (%s), lcoef\n",
                paste(tolower(xvars), collapse=" "),
                paste(tolower(yvars), collapse=" "))
      )
    ) # fin switch cas Stata
  ) # fin switch logiciel
})

  observeEvent(input$show_syntax_modal, {
    showModal(modalDialog(
      title=tags$span(icon("code"),
        sprintf(" Syntaxe %s — CANCOR",
          switch(input$syntax_logiciel, r="R (CCA)", stata="Stata"))),
      size="xl", easyClose=TRUE,
      footer=tagList(
        downloadButton("dl_syntax_modal","⬇️ Télécharger",class="btn-success btn-sm"),
        modalButton("Fermer")),
      pre(syntax_text(),
          style="font-size:0.82rem;max-height:65vh;overflow-y:auto;
                 background:#f8f9fa;border:1px solid #dee2e6;
                 padding:12px;border-radius:4px;")
    ))
  })

  observeEvent(input$show_syntax_modal2, {
    showModal(modalDialog(
      title=tags$span(icon("code"),
        sprintf(" Syntaxe %s — CANCOR",
          switch(input$syntax_logiciel2, r="R (CCA)", stata="Stata"))),
      size="xl", easyClose=TRUE,
      footer=tagList(
        downloadButton("dl_syntax_modal2","⬇️ Télécharger",class="btn-success btn-sm"),
        modalButton("Fermer")),
      pre(syntax_text(),
          style="font-size:0.82rem;max-height:65vh;overflow-y:auto;
                 background:#f8f9fa;border:1px solid #dee2e6;
                 padding:12px;border-radius:4px;")
    ))
  })

  output$dl_syntax <- downloadHandler(
    filename = function() {
      ext <- switch(input$syntax_logiciel, r="R", stata="do")
      paste0("cancor_syntaxe_", input$syntax_logiciel, ".", ext)
    },
    content = function(file) writeLines(syntax_text(), file)
  )
  output$dl_syntax_modal <- downloadHandler(
    filename = function() {
      ext <- switch(input$syntax_logiciel, r="R", stata="do")
      paste0("cancor_syntaxe_.", ext)
    },
    content = function(file) writeLines(syntax_text(), file)
  )
  output$dl_syntax_modal2 <- downloadHandler(
    filename = function() {
      ext <- switch(input$syntax_logiciel2, r="R", stata="do")
      paste0("cancor_syntaxe_.", ext)
    },
    content = function(file) writeLines(syntax_text(), file)
  )

  # ── Rapport ─────────────────────────────────────────────────────────────────

rapport_path <- reactiveVal(NULL)

observeEvent(input$gen_rapport, {
  withProgress(message="Generation du rapport...", value=0, {

    incProgress(0.1, detail="Preparation des donnees")
    gen   <- sim_data_all()        # liste complète
    cr    <- cancor_result()
    sects <- input$rapport_sections

    # Utiliser les vraies dimensions depuis gen
    p  <- gen$p_eff
    q  <- gen$q_eff
    s  <- min(p, q)
    rc <- cr$res$cor
    N  <- nrow(gen$df)

    params_list <- list(
      N       = N,
      p       = p, q = q, s = s,
      rc      = rc,
      rxx     = if (input$source_donnees=="sim") input$rxx else NA,
      ryy     = if (input$source_donnees=="sim") input$ryy else NA,
      source  = input$source_donnees,
      cas_nom = detect_cas(p, q, gen$type_x, gen$type_y)$nom,
      type_x  = gen$type_x,
      type_y  = gen$type_y,
      names_x = gen$names_x,
      names_y = gen$names_y)

    # Fichiers temporaires — sauvegarder X et Y séparément
    rds_df <- tempfile(fileext=".rds")
    rds_p  <- tempfile(fileext=".rds")
    rds_s  <- tempfile(fileext=".rds")
    rds_X  <- tempfile(fileext=".rds")
    rds_Y  <- tempfile(fileext=".rds")

    saveRDS(gen$df,      rds_df)
    saveRDS(params_list, rds_p)
    saveRDS(sects,       rds_s)
    saveRDS(gen$X,       rds_X)
    saveRDS(gen$Y,       rds_Y)

    incProgress(0.2, detail="Preparation du template")

    template_path <- "rapport_cancor_template.Rmd"
    template <- readLines(template_path)
    template <- gsub("rds_df", deparse(rds_df), template, fixed=TRUE)
    template <- gsub("rds_p",  deparse(rds_p),  template, fixed=TRUE)
    template <- gsub("rds_s",  deparse(rds_s),  template, fixed=TRUE)
    template <- gsub("rds_X",  deparse(rds_X),  template, fixed=TRUE)
    template <- gsub("rds_Y",  deparse(rds_Y),  template, fixed=TRUE)

    rmd_path <- tempfile(fileext=".Rmd")
    writeLines(template, rmd_path)

    incProgress(0.5, detail="Compilation Rmarkdown")

    fmt     <- if (input$rapport_format=="html") "html_document" else "word_document"
    out_ext <- if (input$rapport_format=="html") ".html" else ".docx"

    out_path <- tryCatch({
      rmarkdown::render(rmd_path,
                        output_format = fmt,
                        output_file   = tempfile(fileext=out_ext),
                        quiet         = TRUE)
    }, error=function(e) {
      showNotification(paste("Erreur:", e$message), type="error")
      NULL
    })

    incProgress(0.9, detail="Finalisation")
    if (!is.null(out_path)) {
      rapport_path(out_path)
      showNotification("Rapport genere avec succes !", type="message")
    }
  })
})

output$dl_rapport_ui <- renderUI({
  req(rapport_path())
  ext <- if (input$rapport_format == "html") "html" else "docx"
  downloadButton("dl_rapport",
    paste0("Telecharger le rapport (.", ext, ")"),
    class="btn-success w-100")
})

output$dl_rapport <- downloadHandler(
  filename = function() {
    ext <- if (input$rapport_format == "html") "html" else "docx"
    paste0("rapport_CANCOR_", Sys.Date(), ".", ext)
  },
  content = function(file) file.copy(rapport_path(), file)
)

  
  # Résultats de permutation (stockés réactivement)
perm_result <- reactiveVal(NULL)

observeEvent(input$run_perm, {
  withProgress(message="Permutations en cours...", value=0, {
    cr    <- cancor_result()
    X     <- cr$X; Y <- cr$Y
    incProgress(0.3, detail="Calcul en cours...")
    
    res <- tryCatch(
      p.perm(X, Y, nboot=input$nboot, rhostart=1, type="Wilks"),
      error=function(e) { 
        showNotification(paste("Erreur:", e$message), type="error")
        NULL 
      })
    
    incProgress(0.9)
    perm_result(res)
    if (!is.null(res))
      showNotification("Test de permutation terminé !", type="message")
  })
})

output$perm_results <- renderPrint({
  res <- perm_result(); req(res)
  cat("══════════════════════════════════════\n")
  cat("  TEST DE PERMUTATION (Wilks Λ)\n")
  cat(sprintf("  %d permutations\n", res$nboot))
  cat("══════════════════════════════════════\n\n")
  cat(sprintf("  Wilks Λ observé    = %.4f\n", res$stat0))
  cat(sprintf("  Wilks Λ moyen H₀   = %.4f\n", mean(res$stat)))
  cat(sprintf("  Wilks Λ médian H₀  = %.4f\n", median(res$stat)))
  cat(sprintf("  N excès            = %d\n",    res$nexcess))
  cat(sprintf("  p-value perm.      = %.4f",    res$p.value))
  sig <- ifelse(res$p.value<0.001,"***", ifelse(res$p.value<0.01,"**",
         ifelse(res$p.value<0.05,"*","ns")))
  cat(sprintf(" %s\n\n", sig))
  cat(sprintf("  Interprétation : %d/%d permutations (%.1f%%)\n",
              res$nexcess, res$nboot, res$p.value*100))
  cat("  ont produit un Wilks Λ ≤ au Λ observé.\n")
  cat(sprintf("  → La relation canonique est %s.\n",
              ifelse(res$p.value < 0.05,
                     "statistiquement significative ✅",
                     "non significative ❌")))
})

output$plot_perm <- renderPlot({
  res <- perm_result(); req(res)
  df_p <- data.frame(wilks=res$stat)  # res$stat = distribution des permutations
  ggplot(df_p, aes(x=wilks)) +
    geom_histogram(aes(y=after_stat(density)),
                   bins=30, fill="#4C72B0", alpha=0.7, color="white") +
    geom_density(color="#4C72B0", linewidth=0.8) +
    geom_vline(xintercept=res$stat0,
               color="red", linetype="dashed", linewidth=1.2) +
    annotate("text", x=res$stat0, y=Inf,
             label=sprintf("Λ obs = %.4f\np = %.4f",
                           res$stat0, res$p.value),
             vjust=2, hjust=-0.1, color="red", size=4) +
    labs(title=sprintf("Distribution de permutation — Wilks Λ (%d perm.)",
                       res$nboot),
         subtitle="Distribution nulle empirique | Ligne rouge = valeur observée",
         x="Wilks Λ", y="Densité") +
    theme_minimal(base_size=12)
})

# ============================================================================
# MODAUX D'INFORMATION — CANCOR
# Helper + 8 observeEvent
# ============================================================================

# ── Helper ──────────────────────────────────────────────────────────────────
show_info_modal <- function(titre, contenu) {
  showModal(modalDialog(
    title     = tags$span(icon("circle-info"), " ", titre),
    size      = "l",
    easyClose = TRUE,
    footer    = modalButton("Fermer"),
    HTML(contenu)
  ))
}

# ── 1. Corrélations canoniques ───────────────────────────────────────────────
observeEvent(input$info_rc, {
  show_info_modal("Corrélations canoniques — Interprétation", "
<h5>Que représente ce tableau ?</h5>
<p>Chaque ligne correspond à une <strong>dimension canonique</strong> (Rc₁, Rc₂, ...).
Il y en a <em>s = min(p, q)</em> au maximum, ordonnées de la plus forte à la plus faible.</p>

<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Colonne</th><th>Signification</th><th>Repère interprétatif</th></tr>
</thead><tbody>
<tr>
  <td><strong>rc</strong></td>
  <td>Corrélation canonique — corrélation maximale possible entre une combinaison
      linéaire de X (U) et une combinaison linéaire de Y (V) sur cette dimension.</td>
  <td>0.10 = faible<br/>0.30 = modérée<br/>0.50+ = forte</td>
</tr>
<tr>
  <td><strong>Rc²</strong></td>
  <td>Variance partagée entre U_k et V_k sur cette dimension.
      Analogue au R² de la régression.</td>
  <td>Rc²=0.25 → 25% de variance partagée sur cette dimension</td>
</tr>
<tr>
  <td><strong>Wilks Λ</strong></td>
  <td>Test séquentiel : teste si <em>toutes les dimensions à partir de k</em>
      sont nulles simultanément. Λ proche de 0 = relation forte.</td>
  <td>Λ &lt; 0.50 = relation forte<br/>Λ proche de 1 = relation nulle</td>
</tr>
<tr>
  <td><strong>F approx</strong></td>
  <td>Approximation F de Rao — transforme Λ en statistique F
      pour faciliter le test de signification.</td>
  <td>p &lt; 0.05 = dimension significative</td>
</tr>
</tbody></table>

<div class='alert alert-warning mt-3'>
<strong>⚠️ Attention :</strong> Une rc élevée <em>ne signifie pas</em> nécessairement
une redondance élevée ! Consultez l'onglet <strong>Redondance</strong>
pour évaluer l'importance pratique de la relation.
</div>
<div class='alert alert-info'>
<strong>💡 Astuce :</strong> Le test est <em>séquentiel</em> — on teste d'abord
toutes les dimensions ensemble, puis en retirant Rc₁, puis Rc₁ et Rc₂, etc.
On retient les dimensions significatives jusqu'à la première non-significative.
</div>
")
})

# ── 2. Tests globaux (4 critères) ────────────────────────────────────────────
observeEvent(input$info_tests, {
  show_info_modal("Tests de signification — 4 critères multivariés", "
<h5>Pourquoi 4 critères ?</h5>
<p>Chaque critère résume différemment les <em>s</em> valeurs propres (Rc²) de l'analyse.
Ils ne sont pas équivalents et peuvent diverger, surtout avec un petit N.</p>

<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Critère</th><th>Formule</th><th>Sensibilité</th><th>Recommandation</th></tr>
</thead><tbody>
<tr>
  <td><strong>Wilks Λ</strong></td>
  <td>Λ = ∏(1 − Rc²_k)</td>
  <td>Toutes les dimensions</td>
  <td>✅ Le plus utilisé — robuste et général</td>
</tr>
<tr>
  <td><strong>Pillai-Bartlett</strong></td>
  <td>V = Σ Rc²_k</td>
  <td>Toutes les dimensions</td>
  <td>✅ Le plus robuste aux violations de normalité</td>
</tr>
<tr>
  <td><strong>Hotelling-Lawley</strong></td>
  <td>T = Σ Rc²_k/(1−Rc²_k)</td>
  <td>Toutes les dimensions</td>
  <td>Bon avec grand N</td>
</tr>
<tr>
  <td><strong>Roy</strong></td>
  <td>θ = Rc²_max</td>
  <td>Dimension 1 seulement</td>
  <td>⚠️ Conservateur — borne supérieure de la p-value</td>
</tr>
</tbody></table>

<div class='alert alert-info mt-3'>
<strong>💡 Règle pratique :</strong> Si tous les critères concordent → conclusion robuste.
Si Pillai est significatif mais pas Wilks → résultat fragile, augmenter N.
En cas de doute, privilégier <strong>Pillai-Bartlett</strong> (plus robuste).
</div>
<div class='alert alert-warning'>
<strong>⚠️ Avec N petit (&lt; 50) :</strong> préférer le test de permutation
(onglet Permutation) qui ne dépend d'aucune hypothèse distributionnelle.
</div>
")
})

# ── 3. Coefficients standardisés ─────────────────────────────────────────────
observeEvent(input$info_coef, {
  show_info_modal("Coefficients canoniques standardisés — Interprétation", "
<h5>Que sont les coefficients canoniques ?</h5>
<p>Les coefficients définissent les <strong>variables canoniques</strong> U et V
comme combinaisons linéaires des variables originales :</p>
<p style='text-align:center;'>
  U_k = a_{k1}X₁ + a_{k2}X₂ + ... + a_{kp}X_p<br/>
  V_k = b_{k1}Y₁ + b_{k2}Y₂ + ... + b_{kq}Y_q
</p>

<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Type</th><th>Interprétation</th><th>Usage</th></tr>
</thead><tbody>
<tr>
  <td><strong>Bruts</strong></td>
  <td>Coefficients à appliquer directement aux données originales</td>
  <td>Calcul des scores canoniques</td>
</tr>
<tr>
  <td><strong>Standardisés</strong></td>
  <td>Contribution <em>relative</em> de chaque variable — analogues
      aux coefficients β de la régression</td>
  <td>Interprétation et comparaison</td>
</tr>
</tbody></table>

<div class='alert alert-warning mt-3'>
<strong>⚠️ Problème de multicolinéarité :</strong> Comme en régression,
les coefficients canoniques sont <em>instables</em> en présence de
multicolinéarité entre variables du même ensemble.
Une variable peut avoir un coefficient faible malgré une forte relation
avec la dimension canonique.
</div>
<div class='alert alert-info'>
<strong>💡 Recommandation de Timm (2002) :</strong> Préférer la
<strong>structure canonique (loadings)</strong> pour l'interprétation
— elle est moins sensible à la multicolinéarité.
Les coefficients servent surtout à calculer les scores U et V.
</div>
")
})

# ── 4. Structure canonique (loadings) ────────────────────────────────────────
observeEvent(input$info_loadings, {
  show_info_modal("Structure canonique (loadings) — Interprétation", "
<h5>Qu'est-ce que la structure canonique ?</h5>
<p>La structure canonique (ou <em>loadings</em>) représente les
<strong>corrélations</strong> entre les variables originales et les variables
canoniques U et V — contrairement aux coefficients qui mesurent des poids.</p>

<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Notation</th><th>Signification</th></tr>
</thead><tbody>
<tr><td><strong>r(X_j, U_k)</strong></td>
    <td>Loading X : corrélation entre la variable X_j et la variable canonique U_k.
        Indique dans quelle mesure X_j contribue à la k-ème dimension canonique.</td></tr>
<tr><td><strong>r(Y_j, V_k)</strong></td>
    <td>Loading Y : corrélation entre la variable Y_j et la variable canonique V_k.</td></tr>
<tr><td><strong>r(X_j, V_k)</strong></td>
    <td>Corrélation croisée : corrélation entre X_j et la variable canonique
        de l'autre ensemble. Mesure l'association inter-ensembles directe.</td></tr>
</tbody></table>

<h5 class='mt-3'>Règles d'interprétation</h5>
<ul>
  <li><strong>|r| ≥ 0.30</strong> → loading substantiel (règle de Comrey, 1973)</li>
  <li><strong>|r| ≥ 0.45</strong> → loading important</li>
  <li><strong>|r| ≥ 0.71</strong> → loading fort (≥ 50% de variance commune)</li>
  <li>Le <strong>signe</strong> indique la direction de la relation</li>
</ul>

<div class='alert alert-success mt-3'>
<strong>✅ Avantage sur les coefficients :</strong> La structure canonique est
<em>moins sensible à la multicolinéarité</em> et plus stable d'un échantillon
à l'autre. C'est l'indicateur privilégié pour l'interprétation substantielle
des dimensions canoniques.
</div>
<div class='alert alert-info'>
<strong>💡 Heatmap :</strong> Les cases en bleu foncé indiquent des loadings
positifs élevés, en orange foncé des loadings négatifs élevés.
Les cases proches du blanc indiquent un loading négligeable.
</div>
")
})

# ── 5. Redondance ────────────────────────────────────────────────────────────
observeEvent(input$info_redondance, {
  show_info_modal("Indices de redondance — Interprétation", "
<h5>Pourquoi calculer la redondance ?</h5>
<p>Une corrélation canonique élevée n'implique pas nécessairement que les deux
ensembles partagent beaucoup de variance. La <strong>redondance</strong>
(Stewart & Love, 1968) mesure la proportion de variance d'un ensemble
expliquée par <em>l'autre</em> ensemble via les variables canoniques.</p>

<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Indice</th><th>Formule</th><th>Interprétation</th></tr>
</thead><tbody>
<tr>
  <td><strong>Ad(X)</strong></td>
  <td>VE_k = (1/p) Σ r²(X_j, U_k)</td>
  <td>Variance de X expliquée par <em>sa propre</em> variable canonique U_k.
      <br/>VE &gt; 0.50 → U_k représente bien X
      <br/>VE &lt; 0.25 → représentation faible</td>
</tr>
<tr>
  <td><strong>Rd(X|Y)</strong></td>
  <td>Rd_k = VE_k(X) × Rc²_k</td>
  <td>Variance de X expliquée par V_k (variable canonique de Y).
      C'est la mesure pratique la plus utile.</td>
</tr>
<tr>
  <td><strong>Stewart-Love</strong></td>
  <td>SL = Σ Rd_k</td>
  <td>Redondance totale cumulée sur toutes les dimensions.
      <br/>SL &lt; 0.10 → faible
      <br/>SL 0.10–0.30 → modérée
      <br/>SL &gt; 0.30 → forte</td>
</tr>
</tbody></table>

<div class='alert alert-warning mt-3'>
<strong>⚠️ Exemple classique :</strong> Rc₁ = 0.90 mais Ad(X)=0.30,
donc Rd = 0.30 × 0.81 = 0.24. Malgré une rc très élevée,
seulement 24% de la variance de X est expliquée par Y !
</div>
<div class='alert alert-info'>
<strong>💡 Note :</strong> Rd(X|Y) ≠ Rd(Y|X) en général —
la redondance n'est pas symétrique, contrairement à la corrélation canonique.
</div>
")
})

# ── 6. Biplot ────────────────────────────────────────────────────────────────
observeEvent(input$info_biplot, {
  show_info_modal("Biplot canonique — Comment le lire ?", "
<h5>Qu'est-ce qu'un biplot ?</h5>
<p>Le biplot superpose deux représentations sur le même graphique :</p>
<ul>
  <li><strong>Points</strong> (gris) → individus, positionnés selon leurs
      <em>scores canoniques</em> U₁ (axe horizontal) et U₂ (axe vertical)</li>
  <li><strong>Flèches X</strong> (bleues) → variables X, leur direction indique
      la corrélation avec les dimensions canoniques</li>
  <li><strong>Flèches Y</strong> (orange) → variables Y, idem</li>
</ul>

<h5 class='mt-3'>Règles de lecture</h5>
<table class='table table-bordered table-sm'>
<thead class='table-light'>
<tr><th>Élément</th><th>Interprétation</th></tr>
</thead><tbody>
<tr>
  <td>Flèche <strong>longue</strong></td>
  <td>Variable bien représentée sur ces 2 dimensions</td>
</tr>
<tr>
  <td>Flèche <strong>courte</strong></td>
  <td>Variable mal représentée — chercher sur d'autres dimensions</td>
</tr>
<tr>
  <td>Flèches <strong>parallèles</strong></td>
  <td>Variables fortement corrélées positivement</td>
</tr>
<tr>
  <td>Flèches <strong>opposées</strong> (180°)</td>
  <td>Variables fortement corrélées négativement</td>
</tr>
<tr>
  <td>Flèches <strong>perpendiculaires</strong> (90°)</td>
  <td>Variables non corrélées</td>
</tr>
<tr>
  <td>Flèche X et flèche Y <strong>dans la même direction</strong></td>
  <td>Ces variables X et Y sont positivement liées inter-ensembles</td>
</tr>
</tbody></table>

<div class='alert alert-warning mt-3'>
<strong>⚠️ Limites :</strong> Le biplot ne montre que les 2 premières dimensions.
Si Rc₃ est importante, une partie de l'information n'est pas visible.
Toujours vérifier la proportion de variance représentée (Rc₁² + Rc₂²).
</div>
")
})

# ── 7. Cercle des corrélations ────────────────────────────────────────────────
observeEvent(input$info_cercle, {
  show_info_modal("Cercle des corrélations — Comment le lire ?", "
<h5>Qu'est-ce que le cercle des corrélations ?</h5>
<p>Le cercle des corrélations représente les <strong>loadings canoniques</strong>
de toutes les variables sur les deux premières dimensions. Contrairement au biplot,
il ne montre pas les individus — il se concentre sur les variables.</p>

<h5 class='mt-3'>Règles de lecture</h5>
<table class='table table-bordered table-sm'>
<thead class='table-light'>
<tr><th>Position</th><th>Signification</th></tr>
</thead><tbody>
<tr>
  <td>Variable <strong>proche du bord</strong> du cercle</td>
  <td>Bien représentée sur les 2 dimensions — loading fort</td>
</tr>
<tr>
  <td>Variable <strong>proche du centre</strong></td>
  <td>Mal représentée — chercher sur d'autres dimensions</td>
</tr>
<tr>
  <td>Variables <strong>proches l'une de l'autre</strong></td>
  <td>Fortement corrélées positivement entre elles</td>
</tr>
<tr>
  <td>Variables <strong>opposées</strong></td>
  <td>Fortement corrélées négativement</td>
</tr>
<tr>
  <td>Flèche X et flèche Y <strong>proches</strong></td>
  <td>Ces variables X et Y sont fortement liées inter-ensembles</td>
</tr>
</tbody></table>

<div class='alert alert-info mt-3'>
<strong>💡 Différence avec le biplot :</strong>
<ul style='margin-bottom:0;'>
  <li>Le <strong>biplot</strong> montre individus + variables</li>
  <li>Le <strong>cercle</strong> se concentre sur les relations entre variables</li>
  <li>Dans le cercle, la longueur des flèches = qualité de représentation</li>
  <li>L'angle entre deux flèches ≈ arccos(r) de leur corrélation</li>
</ul>
</div>
<div class='alert alert-warning'>
<strong>⚠️ Les variables X (bleues) et Y (orange) sont sur des espaces différents</strong>
(U et V respectivement). La proximité entre une flèche X et une flèche Y
reflète leur corrélation <em>croisée</em>, pas leur corrélation directe.
</div>
")
})

# ── 8. Scores U vs V ──────────────────────────────────────────────────────────
observeEvent(input$info_scores, {
  show_info_modal("Scores canoniques U vs V — Interprétation", "
<h5>Que représentent les scores canoniques ?</h5>
<p>Pour chaque individu <em>i</em>, les scores canoniques sont :</p>
<p style='text-align:center;'>
  U_{ik} = a'_k × X_i (combinaison linéaire de ses variables X)<br/>
  V_{ik} = b'_k × Y_i (combinaison linéaire de ses variables Y)
</p>
<p>La corrélation entre U_k et V_k est exactement <strong>rc_k</strong>.</p>

<h5 class='mt-3'>Comment lire ce graphique ?</h5>
<table class='table table-bordered table-sm'>
<thead class='table-light'>
<tr><th>Observation</th><th>Interprétation</th></tr>
</thead><tbody>
<tr>
  <td>Points <strong>alignés</strong> sur la droite de régression</td>
  <td>Relation canonique forte — rc élevé</td>
</tr>
<tr>
  <td>Points <strong>dispersés</strong> autour de la droite</td>
  <td>Relation canonique faible — rc bas</td>
</tr>
<tr>
  <td>Point <strong>loin de la droite</strong></td>
  <td>Individu atypique — vérifier si valeur aberrante</td>
</tr>
<tr>
  <td><strong>Pente positive</strong></td>
  <td>Relation positive entre les deux ensembles sur cette dimension</td>
</tr>
<tr>
  <td><strong>Pente négative</strong></td>
  <td>Relation négative — possible si les loadings ont des signes opposés</td>
</tr>
</tbody></table>

<div class='alert alert-info mt-3'>
<strong>💡 Utilité pratique :</strong> Les scores canoniques permettent de :
<ul style='margin-bottom:0;'>
  <li>Identifier des individus atypiques (outliers)</li>
  <li>Former des groupes homogènes (clustering)</li>
  <li>Vérifier la linéarité de la relation canonique</li>
  <li>Créer des indices composites résumant chaque ensemble</li>
</ul>
</div>
")
})

observeEvent(input$info_rxx, {
  show_info_modal("Matrice Rxx — Corrélations intra-ensemble X", "
<h5>Que représente Rxx ?</h5>
<p>Rxx est la matrice de corrélation entre les <strong>variables X</strong>
(ensemble 1). Elle mesure les associations <em>internes</em> à cet ensemble,
indépendamment de Y.</p>
<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Valeur</th><th>Interprétation</th></tr>
</thead><tbody>
<tr><td>r proche de 0</td><td>Variables X indépendantes — chacune apporte une information distincte</td></tr>
<tr><td>r élevé (> 0.70)</td><td>Multicolinéarité — risque d'instabilité des coefficients canoniques</td></tr>
<tr><td>Diagonale = 1</td><td>Chaque variable est parfaitement corrélée avec elle-même</td></tr>
</tbody></table>
<div class='alert alert-warning mt-3'>
<strong>⚠️ Multicolinéarité :</strong> Si plusieurs variables X sont très
fortement corrélées (|r| > 0.80), les coefficients canoniques peuvent être
instables. Dans ce cas, préférer la <strong>structure canonique</strong>
(loadings) pour l'interprétation.
</div>
<div class='alert alert-info'>
<strong>💡 Lecture de la heatmap :</strong> Bleu foncé = corrélation positive
forte | Orange foncé = corrélation négative forte | Blanc = corrélation nulle.
</div>
")
})

observeEvent(input$info_ryy, {
  show_info_modal("Matrice Ryy — Corrélations intra-ensemble Y", "
<h5>Que représente Ryy ?</h5>
<p>Ryy est la matrice de corrélation entre les <strong>variables Y</strong>
(ensemble 2). Elle mesure les associations <em>internes</em> à cet ensemble.</p>
<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Valeur</th><th>Interprétation</th></tr>
</thead><tbody>
<tr><td>r proche de 0</td><td>Variables Y indépendantes — chacune mesure une dimension distincte</td></tr>
<tr><td>r élevé (> 0.70)</td><td>Multicolinéarité — même problème que pour Rxx</td></tr>
</tbody></table>
<div class='alert alert-info mt-3'>
<strong>💡 Rôle de Ryy dans la CANCOR :</strong> Ryy intervient dans le calcul
des vecteurs canoniques via la décomposition de R⁻¹ₓₓ Rxy R⁻¹yy Ryx.
Une Ryy proche de la singularité (variables trop corrélées) peut rendre
l'analyse instable.
</div>
")
})

observeEvent(input$info_rxy, {
  show_info_modal("Matrice Rxy — Corrélations inter-ensembles", "
<h5>Que représente Rxy ?</h5>
<p>Rxy est la matrice des corrélations entre <strong>chaque variable X</strong>
et <strong>chaque variable Y</strong>. C'est le <em>cœur</em> de l'analyse
canonique — c'est cette matrice que la CANCOR cherche à résumer de façon optimale.</p>
<table class='table table-bordered table-sm mt-3'>
<thead class='table-light'>
<tr><th>Élément r(Xⱼ, Yₖ)</th><th>Interprétation</th></tr>
</thead><tbody>
<tr><td>Valeurs élevées</td><td>Association forte entre cette variable X et cette variable Y</td></tr>
<tr><td>Valeurs proches de 0</td><td>Peu d'association directe entre ces deux variables</td></tr>
<tr><td>Structure en blocs</td><td>Certaines variables X sont liées à certaines variables Y — dimensions canoniques distinctes</td></tr>
</tbody></table>
<div class='alert alert-success mt-3'>
<strong>✅ Lien avec les dimensions canoniques :</strong> La première dimension
canonique (U₁, V₁) maximise la corrélation globale résumant Rxy. Si Rxy
présente une structure en blocs, plusieurs dimensions canoniques seront
nécessaires pour la capturer complètement.
</div>
<div class='alert alert-info'>
<strong>💡 Avant l'analyse :</strong> Examinez Rxy pour avoir une idée visuelle
des associations inter-ensembles. Des valeurs toutes faibles suggèrent que
les corrélations canoniques seront faibles — l'analyse sera peu informative.
</div>
")
})

observeEvent(input$info_perm, {
  show_info_modal("Test de permutation — Principe et interprétation", "
<h5>Principe</h5>
<p>On permute aléatoirement les lignes de Y <em>sans</em> toucher à X,
ce qui détruit toute relation entre les deux ensembles. On recalcule
Wilks Λ sur chaque permutation — cela construit la
<strong>distribution nulle empirique</strong> sous H₀ : aucune relation canonique.</p>
<p>La <strong>p-value</strong> = proportion de permutations où Λ ≤ Λ observé.</p>

<h5 class='mt-3'>Avantages vs tests asymptotiques</h5>
<ul>
  <li>Aucune hypothèse distributionnelle (normalité, homoscédasticité)</li>
  <li>Valide même avec N modeste (&lt; 50)</li>
  <li>Distribution nulle exacte pour cet échantillon spécifique</li>
  <li>Recommandé si N &lt; 50 ou non-normalité suspectée</li>
</ul>

<h5 class='mt-3'>Lecture du graphique</h5>
<p>La <strong>ligne rouge verticale</strong> indique la valeur de Wilks Λ observée.
L'histogramme représente la distribution de Λ sous H₀ (permutations).</p>
<ul>
  <li>Ligne rouge <strong>à gauche</strong> de la distribution → p-value petite → relation significative</li>
  <li>Ligne rouge <strong>au milieu</strong> de la distribution → p-value grande → relation non significative</li>
</ul>

<div class='alert alert-info mt-3'>
<strong>💡 Nombre de permutations :</strong> 5 000 donnent une p-value
précise à 0.001 près. Pour une publication, 9 999 ou plus sont recommandés
(Manly, 2007). Le temps de calcul dépend de la puissance de votre machine.
</div>
")
})

observeEvent(input$info_graphiques, {
  show_info_modal("Graphiques canoniques — Comment les lire ?", "
<div class='row'>
<div class='col-md-4'>
<h6>🔵 Biplot</h6>
<p>Superpose les <strong>individus</strong> (points gris) et les
<strong>variables</strong> (flèches) sur les 2 premières dimensions.</p>
<ul style='font-size:0.85rem;'>
  <li>Flèche longue = variable bien représentée</li>
  <li>Flèches parallèles = corrélées positivement</li>
  <li>Flèches opposées = corrélées négativement</li>
  <li>Flèches perpendiculaires = non corrélées</li>
</ul>
</div>
<div class='col-md-4'>
<h6>🔴 Cercle des corrélations</h6>
<p>Représente uniquement les <strong>loadings</strong> variables-fonctions.</p>
<ul style='font-size:0.85rem;'>
  <li>Proche du bord = bien représentée</li>
  <li>Proche du centre = mal représentée</li>
  <li>Angle entre flèches ≈ arccos(r)</li>
  <li>X (bleu) et Y (orange) sur espaces distincts</li>
</ul>
</div>
<div class='col-md-4'>
<h6>🟢 Scores U vs V</h6>
<p>Relation entre les scores canoniques des individus.</p>
<ul style='font-size:0.85rem;'>
  <li>Corrélation = exactement rc_k</li>
  <li>Dispersion = force de la relation</li>
  <li>Points éloignés = individus atypiques</li>
</ul>
</div>
</div>
<div class='alert alert-warning mt-3'>
<strong>⚠️ Limite commune :</strong> Ces graphiques ne montrent que les
2 premières dimensions canoniques.
</div>
")
})

# ── Comparaison CANCOR vs méthode classique ──────────────────────────────────
output$comparaison_ui <- renderUI({
  gen <- sim_data_all()
  cas <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)

  # Message si pas de cas prédéfini
  if (cas$nom == "Corrélation canonique générale") {
    return(fluidRow(column(12, card(
      card_header("🔄 Comparaison CANCOR ↔ Méthode classique"),
      card_body(div(class="alert alert-info",
        HTML("<strong>💡 Sélectionnez un cas prédéfini</strong> dans la barre
        latérale pour voir la correspondance entre les résultats CANCOR et
        ceux de la méthode classique équivalente.<br/><br/>
        Exemples disponibles : Pearson, Régression multiple,
        Point-bisériale, Logistique, AFD/MANOVA, Correspondances.")))
    ))))
  }

  # En-tête commun
  header <- fluidRow(column(12, card(
    style="border-left:4px solid #55A868;",
    card_header(paste("🔄 Équivalence :", cas$icon, cas$nom)),
    card_body(uiOutput("comparaison_intro"))
  )))

  # Contenu selon le cas
  contenu <- switch(cas$nom,
    "Corrélation de Pearson" = tagList(
      fluidRow(
        column(6, card(card_header("CANCOR — Rc₁ et Rc₁²"),
          verbatimTextOutput("comp_cancor_pearson"))),
        column(6, card(card_header("cor.test(X, Y)"),
          verbatimTextOutput("comp_classique_pearson")))
      ), br(),
      fluidRow(column(12, card(card_header("Tableau de correspondance"),
        tableOutput("comp_table_pearson"))))
    ),

    "Régression multiple" = tagList(
      fluidRow(
        column(6, card(card_header("CANCOR — Rc₁ et Rc₁²"),
          verbatimTextOutput("comp_cancor_reg"))),
        column(6, card(card_header("lm(Y ~ X1 + X2 + ...)"),
          verbatimTextOutput("comp_classique_reg")))
      ), br(),
      fluidRow(column(12, card(card_header("Tableau de correspondance"),
        tableOutput("comp_table_reg"))))
    ),

    "Régression logistique" = tagList(
      fluidRow(
        column(6, card(card_header("CANCOR — Rc₁ et Rc₁²"),
          verbatimTextOutput("comp_cancor_logit"))),
        column(6, card(card_header("glm(Y ~ X, family=binomial)"),
          verbatimTextOutput("comp_classique_logit")))
      ), br(),
      fluidRow(column(12, card(card_header("Tableau de correspondance"),
        tableOutput("comp_table_logit"))))
    ),

    "Corrélation point-bisériale" = tagList(
      fluidRow(
        column(6, card(card_header("CANCOR — Rc₁"),
          verbatimTextOutput("comp_cancor_pb"))),
        column(6, card(card_header("cor.test(X, Y_dich)"),
          verbatimTextOutput("comp_classique_pb")))
      ), br(),
      fluidRow(column(12, card(card_header("Tableau de correspondance"),
        tableOutput("comp_table_pb"))))
    ),

    "Analyse discriminante / MANOVA" = tagList(
      fluidRow(
        column(6, card(card_header("CANCOR — rc et fonctions"),
          verbatimTextOutput("comp_cancor_afd"))),
        column(6, card(card_header("MASS::lda() et manova()"),
          verbatimTextOutput("comp_classique_afd")))
      ), br(),
      fluidRow(column(12, card(card_header("Tableau de correspondance"),
        tableOutput("comp_table_afd"))))
    ),

    "Analyse des correspondances (approx.)" = tagList(
      fluidRow(
        column(6, card(card_header("CANCOR — rc et dimensions"),
          verbatimTextOutput("comp_cancor_ca"))),
        column(6, card(card_header("ca::ca(tableau)"),
          verbatimTextOutput("comp_classique_ca")))
      ), br(),
      fluidRow(column(12, card(card_header("Tableau de correspondance"),
        tableOutput("comp_table_ca"))))
    ),

    # Fallback
    fluidRow(column(12, card(card_body(
      div(class="alert alert-warning",
        "Pas de comparaison disponible pour ce cas.")))))
  )

  tagList(header, contenu)
})

# ── Intro contextuelle ────────────────────────────────────────────────────────
output$comparaison_intro <- renderUI({
  gen <- sim_data_all()
  cas <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)
  cr  <- cancor_result()
  rc  <- cr$res$cor

  txt <- switch(cas$nom,
    "Corrélation de Pearson" = sprintf(
      "Avec p=1 et q=1, la CANCOR se réduit à la corrélation de Pearson.
       Rc₁ = %.4f doit être identique à r de Pearson.", rc[1]),
    "Régression multiple" = sprintf(
      "Avec q=1 variable continue en Y, Rc₁ = R (corrélation multiple)
       et Rc₁² = R² (coefficient de détermination). Rc₁ = %.4f.", rc[1]),
    "Corrélation point-bisériale" = sprintf(
      "Avec p=1 et q=1 dichotomique, Rc₁ = r point-bisériale. Rc₁ = %.4f.", rc[1]),
    "Régression logistique" = sprintf(
       "Avec q=1 dichotomique, Rc₁² = R² de Cox-Snell.
        Rc₁ = %.4f, Rc₁² = %.4f.", rc[1], rc[1]^2),
    "Analyse discriminante / MANOVA" = sprintf(
      "Avec Y = variables dummy de groupe, les fonctions canoniques =
       fonctions discriminantes, et Wilks Λ est identique. Rc₁ = %.4f.", rc[1]),
    "Analyse des correspondances (approx.)" =
      "Avec X et Y = matrices dummy, la CANCOR approxime l'analyse
       des correspondances sur le tableau de contingence sous-jacent.",
    "")

  div(class="alert alert-success p-2", style="font-size:0.9rem;", txt)
})

# ── Pearson ───────────────────────────────────────────────────────────────────
output$comp_cancor_pearson <- renderPrint({
  cr <- cancor_result(); rc <- cr$res$cor[1]
  cat(sprintf("Rc₁  = %.6f\n", rc))
  cat(sprintf("Rc₁² = %.6f\n", rc^2))
  cat(sprintf("\nN   = %d\n", nrow(cr$X)))
})

output$comp_classique_pearson <- renderPrint({
  gen <- sim_data_all()
  x   <- gen$X[, 1]; y <- gen$Y[, 1]
  res <- cor.test(x, y)
  cat(sprintf("r    = %.6f\n", res$estimate))
  cat(sprintf("r²   = %.6f\n", res$estimate^2))
  cat(sprintf("t(%d) = %.4f\n", res$parameter, res$statistic))
  cat(sprintf("p-value = %s\n",
              ifelse(res$p.value<0.001,"<0.001",round(res$p.value,4))))
  cat(sprintf("IC 95%% : [%.4f, %.4f]\n",
              res$conf.int[1], res$conf.int[2]))
})

output$comp_table_pearson <- renderTable({
  cr  <- cancor_result(); rc <- cr$res$cor[1]
  gen <- sim_data_all()
  r   <- cor(gen$X[,1], gen$Y[,1])
  data.frame(
    `Indicateur`  = c("Corrélation","Variance expliquée","p-value approx."),
    `CANCOR`      = c(round(rc,6), round(rc^2,6), "via Wilks Λ"),
    `cor.test()`  = c(round(r,6),  round(r^2,6),  "via test t"),
    `Égaux ?`     = c(
      ifelse(abs(rc-r)<0.0001,"✅ Oui","❌ Non"),
      ifelse(abs(rc^2-r^2)<0.0001,"✅ Oui","❌ Non"),
      "Équivalent"),
    check.names=FALSE)
}, striped=TRUE, bordered=TRUE)

# ── Régression multiple ───────────────────────────────────────────────────────
output$comp_cancor_reg <- renderPrint({
  cr <- cancor_result(); rc <- cr$res$cor[1]
  cat(sprintf("Rc₁  = %.6f  (= R corrélation multiple)\n", rc))
  cat(sprintf("Rc₁² = %.6f  (= R²)\n", rc^2))
  cat(sprintf("\nN   = %d\n", nrow(cr$X)))
  cat(sprintf("p   = %d prédicteurs\n", ncol(cr$X)))
})

output$comp_classique_reg <- renderPrint({
  gen <- sim_data_all()
  df  <- as.data.frame(cbind(gen$X, y=gen$Y[,1]))
  frm <- as.formula(paste("y ~", paste(colnames(gen$X), collapse="+")))
  mod <- lm(frm, data=df)
  sm  <- summary(mod)
  cat(sprintf("R    = %.6f\n", sqrt(sm$r.squared)))
  cat(sprintf("R²   = %.6f\n", sm$r.squared))
  cat(sprintf("R²aj = %.6f\n", sm$adj.r.squared))
  cat(sprintf("F(%d,%d) = %.4f\n",
              sm$fstatistic[2], sm$fstatistic[3], sm$fstatistic[1]))
  pf  <- pf(sm$fstatistic[1], sm$fstatistic[2], sm$fstatistic[3],
            lower.tail=FALSE)
  cat(sprintf("p-value = %s\n",
              ifelse(pf<0.001,"<0.001",round(pf,4))))
  cat("\nCoefficients :\n")
  print(round(coef(sm)[,1:2], 4))
})

output$comp_table_reg <- renderTable({
  cr  <- cancor_result(); rc <- cr$res$cor[1]
  gen <- sim_data_all()
  df  <- as.data.frame(cbind(gen$X, y=gen$Y[,1]))
  frm <- as.formula(paste("y ~", paste(colnames(gen$X), collapse="+")))
  sm  <- summary(lm(frm, data=df))
  R   <- sqrt(sm$r.squared)
  data.frame(
    `Indicateur`       = c("Corrélation multiple R","R²","p-value"),
    `CANCOR (Rc₁)`     = c(round(rc,6), round(rc^2,6), "via Wilks Λ"),
    `lm() — R`         = c(round(R,6),  round(R^2,6),  "via F"),
    `Égaux ?`          = c(
      ifelse(abs(rc-R)<0.0001,"✅ Oui","❌ Non"),
      ifelse(abs(rc^2-R^2)<0.0001,"✅ Oui","❌ Non"),
      "Équivalent"),
    check.names=FALSE)
}, striped=TRUE, bordered=TRUE)

# ── Point-bisériale ───────────────────────────────────────────────────────────
output$comp_cancor_pb <- renderPrint({
  cr <- cancor_result(); rc <- cr$res$cor[1]
  cat(sprintf("Rc₁  = %.6f  (= r point-bisériale)\n", rc))
  cat(sprintf("Rc₁² = %.6f\n", rc^2))
  cat(sprintf("\nN = %d\n", nrow(cr$X)))
})

output$comp_classique_pb <- renderPrint({
  gen <- sim_data_all()
  res <- cor.test(gen$X[,1], gen$Y[,1])
  cat(sprintf("r_pb = %.6f\n", res$estimate))
  cat(sprintf("r²   = %.6f\n", res$estimate^2))
  cat(sprintf("t(%d) = %.4f\n", res$parameter, res$statistic))
  cat(sprintf("p-value = %s\n",
              ifelse(res$p.value<0.001,"<0.001",round(res$p.value,4))))
  tab <- table(gen$Y[,1])
  cat(sprintf("\nGroupe 0 : n=%d  Groupe 1 : n=%d\n",
              tab["0"], tab["1"]))
})

output$comp_table_pb <- renderTable({
  cr  <- cancor_result(); rc <- cr$res$cor[1]
  gen <- sim_data_all()
  r   <- cor(gen$X[,1], gen$Y[,1])
  data.frame(
    `Indicateur` = c("r point-bisériale","r²"),
    `CANCOR`     = c(round(rc,6), round(rc^2,6)),
    `cor.test()` = c(round(r,6),  round(r^2,6)),
    `Égaux ?`    = c(
      ifelse(abs(rc-r)<0.0001,"✅ Oui","❌ Non"),
      ifelse(abs(rc^2-r^2)<0.0001,"✅ Oui","❌ Non")),
    check.names=FALSE)
}, striped=TRUE, bordered=TRUE)

# ── Logistique ────────────────────────────────────────────────────────────────
output$comp_cancor_logit <- renderPrint({
  cr <- cancor_result(); rc <- cr$res$cor[1]
  cat(sprintf("Rc₁  = %.6f\n", rc))
  cat(sprintf("Rc₁² = %.6f  (= R² de Cox-Snell)\n", rc^2))
  cat(sprintf("\nN = %d\n", nrow(cr$X)))
  cat(sprintf("p = %d prédicteurs\n", ncol(cr$X)))
})

output$comp_classique_logit <- renderPrint({
  gen <- sim_data_all()
  df  <- as.data.frame(cbind(gen$X, y=gen$Y[,1]))
  frm <- as.formula(paste("y ~", paste(colnames(gen$X), collapse="+")))
  mod <- glm(frm, data=df, family=binomial)
  sm  <- summary(mod)
  # R² de Nagelkerke
  L0  <- logLik(glm(y ~ 1, data=df, family=binomial))
  L1  <- logLik(mod)
  N   <- nrow(df)
  R2_cox  <- 1 - exp((2/N)*(as.numeric(L0)-as.numeric(L1)))
  R2_nag  <- R2_cox / (1 - exp((2/N)*as.numeric(L0)))
  cat(sprintf("R² Nagelkerke = %.6f\n", R2_nag))
  cat(sprintf("R² Cox-Snell  = %.6f\n", R2_cox))
  cat(sprintf("AIC = %.2f\n", AIC(mod)))
  cat(sprintf("Déviance nulle    : %.2f\n", sm$null.deviance))
  cat(sprintf("Déviance résiduelle: %.2f\n", sm$deviance))
  cat("\nCoefficients :\n")
  print(round(coef(sm)[,1:2], 4))
})

output$comp_table_logit <- renderTable({
  cr  <- cancor_result(); rc <- cr$res$cor[1]
  gen <- sim_data_all()
  df  <- as.data.frame(cbind(gen$X, y=gen$Y[,1]))
  frm <- as.formula(paste("y ~", paste(colnames(gen$X), collapse="+")))
  mod <- glm(frm, data=df, family=binomial)
  L0  <- logLik(glm(y~1, data=df, family=binomial))
  L1  <- logLik(mod); N <- nrow(df)
  R2_cox <- 1 - exp((2/N)*(as.numeric(L0)-as.numeric(L1)))
  R2_nag <- R2_cox / (1 - exp((2/N)*as.numeric(L0)))
  data.frame(
    `Indicateur`    = c("Rc₁²  vs  R² Cox-Snell",
                        "R² Nagelkerke (pour référence)",
                        "Interprétation"),
    `CANCOR (Rc₁²)` = c(round(rc^2,6), "—",
                         "Variance partagée U₁-V₁"),
    `glm() R²`      = c(round(R2_cox,6), round(R2_nag,6),
                         "Variance expliquée"),
    `Relation`      = c(
      ifelse(abs(rc^2-R2_cox)<0.01,"✅ Identique","⚠️ Vérifier"),
      "Version corrigée de Cox-Snell",
      "Rc₁² = R² Cox-Snell exactement"),
    check.names=FALSE)
}, striped=TRUE, bordered=TRUE)

# ── AFD / MANOVA ──────────────────────────────────────────────────────────────
output$comp_cancor_afd <- renderPrint({
  cr <- cancor_result(); rc <- cr$res$cor
  s  <- length(rc)
  cat("Corrélations canoniques :\n")
  for (k in 1:s)
    cat(sprintf("  Rc%d = %.4f  (Rc%d² = %.4f)\n", k, rc[k], k, rc[k]^2))
  cat(sprintf("\nWilks Λ = %.4f\n", prod(1-rc^2)))
  cat(sprintf("N = %d  p = %d  q = %d\n",
              nrow(cr$X), ncol(cr$X), ncol(cr$Y)))
})

output$comp_classique_afd <- renderPrint({
  gen <- sim_data_all()
  Y   <- gen$Y; k <- ncol(Y)+1
  grp <- rep(1, nrow(Y))
  for (m in 1:ncol(Y)) grp[Y[,m]==1] <- m+1
  grp <- factor(grp)

  # MANOVA
  mod_man <- tryCatch(manova(gen$X ~ grp), error=function(e) NULL)
  if (!is.null(mod_man)) {
    sm <- summary(mod_man, test="Wilks")
    cat("MANOVA — Wilks Λ :\n")
    cat(sprintf("  Λ = %.4f\n", sm$stats[1,"Wilks"]))
    cat(sprintf("  F = %.4f\n", sm$stats[1,"approx F"]))
    pv <- sm$stats[1,"Pr(>F)"]
    cat(sprintf("  p = %s\n\n", ifelse(pv<0.001,"<0.001",round(pv,4))))
  }

  # LDA — corrélations canoniques
  df_lda <- as.data.frame(gen$X); df_lda$grp <- grp
  mod_lda <- tryCatch(MASS::lda(grp ~ ., data=df_lda), error=function(e) NULL)
  if (!is.null(mod_lda)) {
    # Corrélations canoniques LDA = svd / sqrt(N-k)
    # En fait : rc_lda = sqrt(lambda/(1+lambda)) mais ce sont
    # des corrélations entre scores discriminants et groupes
    cat("LDA — Valeurs propres (separation inter/intra) :\n")
    vp <- mod_lda$svd^2
    cat(sprintf("  λ = %s\n", paste(round(vp,4), collapse=", ")))
    cat("\nNOTE : Ces λ mesurent la separation inter/intra-groupes.\n")
    cat("Ils NE correspondent PAS directement aux Rc² de CANCOR.\n\n")
    cat("Correspondance correcte :\n")
    cat("  rc_CANCOR ↔ correlation(scores LDA, groupe)\n")
    # Calculer les scores LDA et leur corrélation avec le groupe
    scores_lda <- predict(mod_lda)$x
    grp_num    <- as.numeric(grp)
    cat("  Corrélations scores LDA - groupe :\n")
    for (j in 1:ncol(scores_lda)) {
      r_j <- cor(scores_lda[,j], grp_num)
      cat(sprintf("    LD%d : r = %.4f  (r² = %.4f)\n",
                  j, r_j, r_j^2))
    }
  }
})

output$comp_table_afd <- renderTable({
  cr  <- cancor_result(); rc <- cr$res$cor
  gen <- sim_data_all()
  Y   <- gen$Y; k <- ncol(Y)+1
  grp <- rep(1, nrow(Y))
  for (m in 1:ncol(Y)) grp[Y[,m]==1] <- m+1
  grp <- factor(grp)

  # Wilks Λ MANOVA
  mod_man    <- tryCatch(manova(gen$X ~ grp), error=function(e) NULL)
  wilks_man  <- if (!is.null(mod_man))
    round(summary(mod_man,test="Wilks")$stats[1,"Wilks"],4) else NA
  wilks_can  <- round(prod(1-rc^2), 4)

  # Corrélations scores LDA - groupe
  df_lda  <- as.data.frame(gen$X); df_lda$grp <- grp
  mod_lda <- tryCatch(MASS::lda(grp ~ ., data=df_lda), error=function(e) NULL)
  r_lda   <- if (!is.null(mod_lda)) {
    scores <- predict(mod_lda)$x
    grp_n  <- as.numeric(grp)
    sapply(1:ncol(scores), function(j) round(abs(cor(scores[,j], grp_n)),4))
  } else rep(NA, length(rc))

  s <- min(length(rc), length(r_lda))

  data.frame(
    `Indicateur`  = c(
      "Wilks Λ (test global)",
      paste0("rc", 1:s, " CANCOR vs |r(LD", 1:s, ", groupe)|")),
    `CANCOR`      = c(
      as.character(wilks_can),
      as.character(round(rc[1:s], 4))),
    `MANOVA/LDA`  = c(
      as.character(wilks_man),
      as.character(r_lda[1:s])),
    `Relation`    = c(
      ifelse(!is.na(wilks_man) && abs(wilks_can-wilks_man)<0.001,
             "✅ Identique", "⚠️ Vérifier"),
      ifelse(abs(rc[1:s] - r_lda[1:s]) < 0.05,
             "✅ Proche", "⚠️ Divergent")),
    check.names=FALSE)
}, striped=TRUE, bordered=TRUE)

# ── Correspondances ───────────────────────────────────────────────────────────
output$comp_cancor_ca <- renderPrint({
  cr <- cancor_result(); rc <- cr$res$cor
  s  <- length(rc)
  cat("Corrélations canoniques :\n")
  for (k in 1:s)
    cat(sprintf("  Rc%d = %.4f\n", k, rc[k]))
  cat(sprintf("\nN = %d  p_eff = %d  q_eff = %d\n",
              nrow(cr$X), ncol(cr$X), ncol(cr$Y)))
  cat("\nNote : avec des variables dummy X et Y,\n")
  cat("la CANCOR approxime l'analyse des\n")
  cat("correspondances sur le tableau de contingence.\n")
})

output$comp_classique_ca <- renderPrint({
  gen <- sim_data_all()
  # Reconstruire tableau de contingence depuis les dummy
  X <- gen$X; Y <- gen$Y
  Rx <- ncol(X)+1; Cy <- ncol(Y)+1
  grp_x <- rep(1,nrow(X)); for(m in 1:ncol(X)) grp_x[X[,m]==1] <- m+1
  grp_y <- rep(1,nrow(Y)); for(m in 1:ncol(Y)) grp_y[Y[,m]==1] <- m+1
  tab <- table(grp_x, grp_y)
  cat("Tableau de contingence reconstruit :\n")
  print(tab)
  cat(sprintf("\nDimensions : %d × %d\n", Rx, Cy))
  cat(sprintf("s = min(%d,%d)-1 = %d dimensions\n",
              Rx, Cy, min(Rx,Cy)-1))
  if (requireNamespace("ca", quietly=TRUE)) {
    mod_ca <- ca::ca(tab)
    cat("\nca::ca() — valeurs singulières :\n")
    cat(sprintf("  %s\n", paste(round(mod_ca$sv,4), collapse=", ")))
    cat("\n(≈ corrélations canoniques)\n")
  } else {
    cat("\nInstaller le package 'ca' pour comparer :\n")
    cat("install.packages('ca')\n")
  }
})

output$comp_table_ca <- renderTable({
  cr  <- cancor_result(); rc <- cr$res$cor
  data.frame(
    `Concept`    = c("Dimensions","Valeurs associées","Méthode"),
    `CANCOR`     = c(paste(length(rc)),
                     paste(round(rc,4),collapse=", "),
                     "cancor(X_dummy, Y_dummy)"),
    `ca::ca()`   = c(paste(length(rc)),
                     "valeurs singulières ≈ rc",
                     "ca(tableau_contingence)"),
    `Relation`   = c("Identiques","Approximativement égales",
                     "Formulations équivalentes"),
    check.names=FALSE)
}, striped=TRUE, bordered=TRUE)

# Mettre à jour les choix de dimensions pour le biplot et les scores
observe({
  cr <- cancor_result()
  s  <- length(cr$res$cor)
  choices <- setNames(1:s, paste("Dim", 1:s,
                                  sprintf("(rc=%.3f)", cr$res$cor)))
  updateSelectInput(session, "biplot_dim1", choices=choices, selected=1)
  updateSelectInput(session, "biplot_dim2", choices=choices,
                    selected=min(2, s))
  updateSelectInput(session, "dim_uv",      choices=choices, selected=1)
})

# ── Biplot avec dimensions sélectionnables ───────────────────────────────────
output$plot_biplot <- renderPlot({
  cr  <- cancor_result()
  ld  <- get_loadings()
  s   <- length(cr$res$cor)
  d1  <- as.integer(input$biplot_dim1)
  d2  <- as.integer(input$biplot_dim2)
  req(d1 <= s, d2 <= s, d1 != d2)

  # Scores individus
  scores <- data.frame(
    Dx = cr$U[, d1],
    Dy = cr$U[, d2])

  # Loadings pour les dimensions choisies
  lx <- ld$lx[, c(d1, d2), drop=FALSE]
  ly <- ld$ly[, c(d1, d2), drop=FALSE]

  df_x <- data.frame(V1=lx[,1], V2=lx[,2],
                     var=rownames(lx), ens="X")
  df_y <- data.frame(V1=ly[,1], V2=ly[,2],
                     var=rownames(ly), ens="Y")
  arr  <- rbind(df_x, df_y)
  sc   <- 0.7 / max(abs(c(lx, ly)))

  ggplot() +
    geom_point(data=scores, aes(x=Dx, y=Dy),
               alpha=0.35, size=1.5, color="gray50") +
    geom_segment(data=arr,
                 aes(x=0, y=0, xend=V1*sc, yend=V2*sc, color=ens),
                 arrow=arrow(length=unit(0.2,"cm")), linewidth=0.9) +
    geom_label(data=arr,
               aes(x=V1*sc*1.15, y=V2*sc*1.15, label=var, color=ens),
               size=3.5, fill="white", label.size=0.2) +
    scale_color_manual(values=c(X="#4C72B0", Y="#DD8452"),
                       name="Ensemble") +
    geom_hline(yintercept=0, linetype="dashed", color="gray80") +
    geom_vline(xintercept=0, linetype="dashed", color="gray80") +
    labs(title    = sprintf("Biplot — Dim %d × Dim %d", d1, d2),
         subtitle = sprintf("Rc%d=%.3f  Rc%d=%.3f",
                            d1, cr$res$cor[d1],
                            d2, cr$res$cor[d2]),
         x = sprintf("Dimension %d", d1),
         y = sprintf("Dimension %d", d2)) +
    theme_minimal(base_size=12) +
    theme(legend.position="bottom")
})

library(rhandsontable)

# ── Tableau de contingence initial ───────────────────────────────────────────
tab_init <- reactive({
  R    <- input$tab_R
  C    <- input$tab_C
  rn   <- trimws(strsplit(input$tab_rownames, ",")[[1]])
  cn   <- trimws(strsplit(input$tab_colnames, ",")[[1]])
  # Ajuster les noms si pas assez
  rn <- c(rn, paste0("L", (length(rn)+1):R))[1:R]
  cn <- c(cn, paste0("C", (length(cn)+1):C))[1:C]
  mat <- matrix(10L, nrow=R, ncol=C,
                dimnames=list(rn, cn))
  as.data.frame(mat)
})

# ── Rendu du rhandsontable ────────────────────────────────────────────────────
output$hot_tableau <- rhandsontable::renderRHandsontable({
  df <- tab_init()
  rhandsontable::rhandsontable(df,
    rowHeaders = rownames(df),
    useTypes   = TRUE,
    stretchH   = "all") %>%
    rhandsontable::hot_cols(type="numeric", format="0") %>%
    rhandsontable::hot_context_menu(allowRowEdit=FALSE, allowColEdit=FALSE)
})

# ── Récupérer le tableau saisi ────────────────────────────────────────────────
get_tableau <- reactive({
  req(input$source_donnees == "tableau")
  if (!is.null(input$hot_tableau)) {
    df  <- rhandsontable::hot_to_r(input$hot_tableau)
    mat <- as.matrix(df)
    mat[is.na(mat)] <- 0L
    mat[mat < 0]    <- 0L
    storage.mode(mat) <- "integer"
    mat
  } else {
    as.matrix(tab_init())
  }
})

# ── Résumé du tableau ─────────────────────────────────────────────────────────
output$tab_summary <- renderPrint({
  tab <- get_tableau()
  cat(sprintf("R = %d lignes\n", nrow(tab)))
  cat(sprintf("C = %d colonnes\n", ncol(tab)))
  cat(sprintf("N = %d observations\n", sum(tab)))
  cat(sprintf("s = %d dimensions\n", min(nrow(tab),ncol(tab))-1))
  cat("\nTableau :\n")
  print(tab)
  cat(sprintf("\nTest chi² :\n"))
  res <- chisq.test(tab)
  cat(sprintf("  χ²(%d) = %.3f\n", res$parameter, res$statistic))
  cat(sprintf("  p = %s\n",
              ifelse(res$p.value<0.001,"<0.001",round(res$p.value,4))))
})

# ── Graphique mosaïque ────────────────────────────────────────────────────────
output$plot_tab_mosaic <- renderPlot({
  tab <- get_tableau()
  df  <- as.data.frame(as.table(tab))
  names(df) <- c("Ligne","Colonne","Freq")
  ggplot(df, aes(x=Ligne, y=Freq, fill=Colonne)) +
    geom_col(position="fill", alpha=0.8) +
    scale_fill_manual(values=grp_colors[1:ncol(tab)]) +
    scale_y_continuous(labels=scales::percent) +
    labs(title="Profils de lignes", x=NULL, y="%") +
    theme_minimal(base_size=11) +
    theme(legend.position="bottom")
})

observe({
  req(input$source_donnees)
  if (input$source_donnees == "tableau") {
    nav_show(id="nav_principal", target="📊 Tableau RxC", select=TRUE)
  } else {
    nav_hide(id="nav_principal", target="📊 Tableau RxC")
  }
})

output$data_context <- renderUI({
  gen <- sim_data_all()
  src <- input$source_donnees
  if (src == "reel") {
    ex  <- input$exemple_reel
    info <- switch(ex,
      rohwer = list(
        titre = "Rohwer (1975) — Aptitudes cognitives → Rendement scolaire",
        contexte = "Étude sur 37 enfants de maternelle défavorisés (low SES).
                    Mesure de cinq aptitudes cognitives (X) et trois indicateurs
                    de rendement scolaire (Y).",
        ref = "Timm, N.H. (2002). Applied Multivariate Analysis. Springer.",
        vars_x = list(
          n     = "Naming — dénomination d'objets",
          s     = "Speed — vitesse de traitement",
          ns    = "Still & Same — discrimination visuelle",
          na    = "Named Opposites — raisonnement verbal",
          ss    = "Sentence Sequence — mémoire séquentielle"),
        vars_y = list(
          SAT   = "Score au test standardisé d'aptitude scolaire",
          PPVT  = "Peabody Picture Vocabulary Test — vocabulaire",
          Raven = "Matrices progressives de Raven — raisonnement non-verbal")
      ),
      lifecycle = list(
        titre = "LifeCycleSavings — Épargne et démographie (n=50 pays)",
        contexte = "Données sur l'épargne personnelle dans 50 pays (années 1960-1970).
                    Relation entre structure démographique (X) et comportement
                    d'épargne (Y).",
        ref = "Belsley, Kuh & Welsch (1980). Regression Diagnostics. Wiley.",
        vars_x = list(
          pop15 = "% de population de moins de 15 ans",
          pop75 = "% de population de plus de 75 ans",
          dpi   = "Revenu disponible per capita (USD)"),
        vars_y = list(
          sr    = "Taux d'épargne personnelle (%)",
          ddpi  = "Taux de croissance du revenu disponible (%)")
      ),
      usarrests = list(
        titre = "USArrests — Criminalité et urbanisation (n=50 États)",
        contexte = "Données sur la criminalité dans les 50 États américains (1973).
                    Relation entre types de crimes (X) et urbanisation (Y).",
        ref = "McNeil, D.R. (1977). Interactive Data Analysis. Wiley.",
        vars_x = list(
          Murder  = "Taux d'homicides (pour 100 000 habitants)",
          Assault = "Taux d'agressions (pour 100 000 habitants)"),
        vars_y = list(
          UrbanPop = "% de population urbaine",
          Rape     = "Taux de viols (pour 100 000 habitants)")
      ),
      pasec_haiti = list(
  titre    = "PASEC — Rendement scolaire en Haïti (n=200 élèves)",
  contexte = "Données synthétiques réalistes basées sur les paramètres
              du Programme d'Analyse des Systèmes Éducatifs de la CONFEMEN
              (PASEC, 2019). Étude des déterminants du rendement scolaire
              en contexte haïtien défavorisé.",
  ref      = "CONFEMEN/PASEC (2019). Rapport international PASEC 2019.
              Dakar : CONFEMEN. Données synthétiques.",
  vars_x   = list(
    age         = "Âge de l'élève (années)",
    redouble    = "Nombre de redoublements",
    prescolaire = "Fréquentation préscolaire (0=non, 1=oui)",
    statut_eco  = "Indice socioéconomique de la famille (0-100)",
    ressources  = "Indice de ressources de l'école (0-100)"),
  vars_y   = list(
    score_fr    = "Score en français (0-100)",
    score_math  = "Score en mathématiques (0-100)",
    score_eveil = "Score en éveil/sciences (0-100)")
),

dhs_haiti = list(
  titre    = "DHS — Santé et facteurs socioéconomiques en Haïti (n=300)",
  contexte = "Données synthétiques réalistes basées sur les paramètres
              de l'Enquête Démographique et de Santé d'Haïti (EMMUS-VI,
              2016-2017). Étude des déterminants socioéconomiques de la
              santé infantile.",
  ref      = "MSPP/IHE/ICF (2018). Enquête Mortalité, Morbidité et
              Utilisation des Services (EMMUS-VI). Port-au-Prince.
              Données synthétiques.",
  vars_x   = list(
    educ_mere   = "Niveau de scolarité de la mère (années)",
    richesse    = "Indice de richesse du ménage (0-100)",
    rural       = "Zone de résidence (0=urbain, 1=rural)",
    acces_eau   = "Accès à l'eau potable (0=non, 1=oui)",
    acces_soins = "Accès aux soins de santé (0=non, 1=oui)"),
  vars_y   = list(
    vaccination = "Score de vaccination (0-8 vaccins)",
    nutrition   = "Score nutritionnel z-score (-4 à +3)",
    mortalite   = "Décès enfant < 5 ans (0=non, 1=oui)")
)
    )

    div(class="alert alert-info p-3 mb-3",
      tags$h5(icon("database"), " ", info$titre),
      tags$p(info$contexte),
      fluidRow(
        column(6,
          tags$h6("Ensemble X — Variables prédicteurs :"),
          tags$ul(lapply(names(info$vars_x), function(v)
            tags$li(tags$code(v), " — ", info$vars_x[[v]])
          ))
        ),
        column(6,
          tags$h6("Ensemble Y — Variables critères :"),
          tags$ul(lapply(names(info$vars_y), function(v)
            tags$li(tags$code(v), " — ", info$vars_y[[v]])
          ))
        )
      ),
      tags$p(tags$small(tags$em(paste("Référence :", info$ref)),
                        style="color:gray;"))
    )
  }
})

observeEvent(input$preview_rapport, {
  req(rapport_path())
  if (input$rapport_format == "html") {
    # Ouvrir dans un nouvel onglet — léger et rapide
    browseURL(rapport_path())
  } else {
    showModal(modalDialog(
      title     = "Aperçu non disponible",
      size      = "s",
      easyClose = TRUE,
      footer    = modalButton("Fermer"),
      div(class="alert alert-info",
          icon("info-circle"),
          " L'aperçu est disponible uniquement pour le format HTML.",
          br(), br(),
          "Téléchargez le fichier Word pour le consulter.")
    ))
  }
})

output$dl_rapport_modal <- downloadHandler(
  filename = function() {
    ext <- if (input$rapport_format=="html") "html" else "docx"
    paste0("rapport_CANCOR_", Sys.Date(), ".", ext)
  },
  content = function(file) file.copy(rapport_path(), file)
)

observe({
  if (is.null(rapport_path())) {
    shinyjs::disable("preview_rapport")
  } else {
    shinyjs::enable("preview_rapport")
  }
})

output$interp_fonctions <- renderPrint({
  ld  <- get_loadings()
  cr  <- cancor_result()
  rc  <- cr$res$cor
  s   <- min(ncol(cr$X), ncol(cr$Y))
  gen <- sim_data_all()
  cas <- detect_cas(gen$p_eff, gen$q_eff, gen$type_x, gen$type_y)

  cat("══════════════════════════════════════════════\n")
  cat(sprintf("  %s %s\n", cas$icon, toupper(cas$nom)))
  cat("══════════════════════════════════════════════\n\n")

  for (k in 1:s) {
    cat(sprintf("Dimension %d  (Rc%d = %.3f, Rc%d² = %.3f)\n",
                k, k, rc[k], k, rc[k]^2))
    cat("─────────────────────────────────────────────\n")
    lx <- ld$lx[,k]; ly <- ld$ly[,k]
    lx_ord <- sort(abs(lx), decreasing=TRUE)
    ly_ord <- sort(abs(ly), decreasing=TRUE)
    cat(sprintf("  U%d — Variables X (|loading| >= 0.30) :\n", k))
    dom_x <- FALSE
    for (nm in names(lx_ord)) {
      if (abs(lx[nm]) >= 0.30) {
        cat(sprintf("    %-10s : r = %+.3f\n", nm, lx[nm]))
        dom_x <- TRUE
      }
    }
    if (!dom_x)
      cat(sprintf("    (max = %+.3f sur %s)\n",
                  lx[names(lx_ord)[1]], names(lx_ord)[1]))
    cat(sprintf("  V%d — Variables Y (|loading| >= 0.30) :\n", k))
    dom_y <- FALSE
    for (nm in names(ly_ord)) {
      if (abs(ly[nm]) >= 0.30) {
        cat(sprintf("    %-10s : r = %+.3f\n", nm, ly[nm]))
        dom_y <- TRUE
      }
    }
    if (!dom_y)
      cat(sprintf("    (max = %+.3f sur %s)\n",
                  ly[names(ly_ord)[1]], names(ly_ord)[1]))
    cat("\n")
  }
})

# ── Concepts — outputs ───────────────────────────────────────────────────────

# Plot de base — deux ensembles liés
output$plot_concept_base <- renderPlot({
  set.seed(42)
  N <- 80
  # Facteur latent commun
  F <- rnorm(N)
  X1 <- 0.7*F + rnorm(N, 0, 0.7)
  X2 <- 0.6*F + rnorm(N, 0, 0.8)
  Y1 <- 0.8*F + rnorm(N, 0, 0.6)
  Y2 <- 0.5*F + rnorm(N, 0, 0.9)

  df_x <- data.frame(var=rep(c("X1","X2"), each=N),
                     val=c(X1, X2),
                     id =rep(1:N, 2))
  df_y <- data.frame(var=rep(c("Y1","Y2"), each=N),
                     val=c(Y1, Y2),
                     id =rep(1:N, 2))

  # Scores canoniques simplifiés
  U <- 0.6*X1 + 0.5*X2
  V <- 0.7*Y1 + 0.4*Y2
  U <- scale(U)[,1]; V <- scale(V)[,1]

  df_uv <- data.frame(U=U, V=V)
  rc_obs <- round(cor(U, V), 3)

  ggplot(df_uv, aes(x=U, y=V)) +
    geom_point(alpha=0.5, color="#4C72B0", size=2.5) +
    geom_smooth(method="lm", se=TRUE, color="#DD8452",
                fill="#DD8452", alpha=0.2, linewidth=1.2) +
    annotate("text", x=-2.5, y=2.5,
             label=sprintf("Rc₁ = %s", rc_obs),
             size=5, color="#C44E52", fontface="bold") +
    labs(title="Variables canoniques U₁ vs V₁",
         subtitle="La corrélation entre U₁ (combinaison de X) et V₁ (combinaison de Y) = Rc₁",
         x="U₁ = a₁X₁ + a₂X₂  (scores ensemble X)",
         y="V₁ = b₁Y₁ + b₂Y₂  (scores ensemble Y)") +
    theme_minimal(base_size=12)
})

# Plot r vs rc
output$plot_concept_r_vs_rc <- renderPlot({
  set.seed(42)
  N   <- 100
  rc1 <- input$concept_r_rc
  F   <- rnorm(N)
  X1  <- 0.7*F + rnorm(N, 0, sqrt(1-0.49))
  X2  <- 0.5*F + rnorm(N, 0, sqrt(1-0.25))
  Y1  <- rc1*F + rnorm(N, 0, sqrt(1-rc1^2))
  Y2  <- 0.6*rc1*F + rnorm(N, 0, sqrt(1-0.36*rc1^2))

  U <- scale(0.6*X1 + 0.4*X2)[,1]
  V <- scale(0.7*Y1 + 0.4*Y2)[,1]
  rc_obs <- round(cor(U, V), 3)

  ggplot(data.frame(U=U, V=V), aes(x=U, y=V)) +
    geom_point(alpha=0.4, color="#4C72B0", size=2) +
    geom_smooth(method="lm", se=TRUE, color="#DD8452",
                alpha=0.2, linewidth=1) +
    annotate("text", x=-2.5, y=2.5,
             label=sprintf("Rc₁ observé ≈ %s", rc_obs),
             size=4.5, color="#C44E52", fontface="bold") +
    labs(title=sprintf("Scores canoniques — Rc₁ théorique = %s", rc1),
         x="U₁", y="V₁") +
    theme_minimal(base_size=12)
})

# Plot U vs V interactif avec poids ajustables
output$plot_concept_uv <- renderPlot({
  set.seed(42)
  N  <- 100
  F  <- rnorm(N)
  X1 <- 0.7*F + rnorm(N, 0, 0.7)
  X2 <- 0.5*F + rnorm(N, 0, 0.9)
  Y1 <- 0.8*F + rnorm(N, 0, 0.6)
  Y2 <- 0.4*F + rnorm(N, 0, 0.9)

  a1 <- input$concept_a1; a2 <- input$concept_a2
  b1 <- input$concept_b1; b2 <- input$concept_b2

  U <- scale(a1*X1 + a2*X2)[,1]
  V <- scale(b1*Y1 + b2*Y2)[,1]
  rc_obs <- round(cor(U, V), 3)

  col <- if (rc_obs >= 0.5) "#55A868" else
         if (rc_obs >= 0.3) "#DD8452" else "#C44E52"

  ggplot(data.frame(U=U, V=V), aes(x=U, y=V)) +
    geom_point(alpha=0.4, color="#4C72B0", size=2) +
    geom_smooth(method="lm", se=TRUE, color=col,
                fill=col, alpha=0.2, linewidth=1.2) +
    annotate("text", x=-2.5, y=2.5,
             label=sprintf("r(U,V) = %s", rc_obs),
             size=5, color=col, fontface="bold") +
    labs(title="Ajustez les poids pour voir l'effet sur r(U,V)",
         x=sprintf("U = %.1f·X₁ + %.1f·X₂", a1, a2),
         y=sprintf("V = %.1f·Y₁ + %.1f·Y₂", b1, b2)) +
    theme_minimal(base_size=12)
})

output$concept_rc_actuel <- renderPrint({
  set.seed(42)
  N  <- 100; F <- rnorm(N)
  X1 <- 0.7*F + rnorm(N,0,0.7); X2 <- 0.5*F + rnorm(N,0,0.9)
  Y1 <- 0.8*F + rnorm(N,0,0.6); Y2 <- 0.4*F + rnorm(N,0,0.9)
  a1 <- input$concept_a1; a2 <- input$concept_a2
  b1 <- input$concept_b1; b2 <- input$concept_b2
  U  <- scale(a1*X1 + a2*X2)[,1]
  V  <- scale(b1*Y1 + b2*Y2)[,1]
  rc_obs <- cor(U, V)
  # CANCOR optimal
  res <- cancor(cbind(X1,X2), cbind(Y1,Y2))
  cat(sprintf("r(U, V) avec vos poids  = %.4f\n", rc_obs))
  cat(sprintf("Rc₁ optimal (CANCOR)    = %.4f\n", res$cor[1]))
  cat(sprintf("Différence              = %.4f\n",
              res$cor[1] - rc_obs))
  cat("\nLa CANCOR trouve automatiquement\n")
  cat("les poids qui MAXIMISENT r(U,V) !\n")
})

# Plot dimensions multiples
output$plot_concept_dims <- renderPlot({
  set.seed(42); N <- 150
  # 3 facteurs indépendants
  F1 <- rnorm(N); F2 <- rnorm(N); F3 <- rnorm(N)
  X1 <- 0.8*F1 + 0.1*F2 + rnorm(N,0,0.5)
  X2 <- 0.6*F1 + 0.2*F2 + rnorm(N,0,0.7)
  X3 <- 0.1*F1 + 0.7*F2 + 0.3*F3 + rnorm(N,0,0.6)
  Y1 <- 0.7*F1 + 0.1*F2 + rnorm(N,0,0.6)
  Y2 <- 0.2*F1 + 0.8*F2 + rnorm(N,0,0.5)
  Y3 <- 0.1*F1 + 0.1*F2 + 0.6*F3 + rnorm(N,0,0.7)

  res <- cancor(cbind(X1,X2,X3), cbind(Y1,Y2,Y3))
  rc  <- round(res$cor, 3)

  Xc <- scale(cbind(X1,X2,X3), scale=FALSE)
  Yc <- scale(cbind(Y1,Y2,Y3), scale=FALSE)
  U  <- Xc %*% res$xcoef
  V  <- Yc %*% res$ycoef

  df_all <- do.call(rbind, lapply(1:3, function(k) {
    data.frame(U=U[,k], V=V[,k],
               Dim=sprintf("Dim %d  (Rc%d = %s)", k, k, rc[k]))
  }))

  ggplot(df_all, aes(x=U, y=V)) +
    geom_point(alpha=0.3, color="#4C72B0", size=1.5) +
    geom_smooth(method="lm", se=TRUE, color="#DD8452",
                fill="#DD8452", alpha=0.2, linewidth=1) +
    facet_wrap(~Dim, nrow=1) +
    labs(title="Trois dimensions canoniques — chacune capture une relation distincte",
         x="Score U_k (ensemble X)",
         y="Score V_k (ensemble Y)") +
    theme_minimal(base_size=11) +
    theme(strip.text=element_text(face="bold"))
})

} # fin server

shinyApp(ui, server)
