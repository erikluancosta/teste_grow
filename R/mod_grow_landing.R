# R/mod_grow_landing.R
# ------------------------------------------------------------
# Módulo Shiny - Landing GROW (unificado + seção Dashboard com mapa)
# ------------------------------------------------------------

library(shiny)
library(htmltools)

`%||%` <- function(a, b) if (!is.null(a)) a else b

nl2br <- function(x) HTML(gsub("\n", "<br/>", htmlEscape(x)))

grow_default_content <- function() {
  list(
    nav = list(
      items = c("SILVER ECONOMY", "SOLUCIONES", "MERCADO", "CIFRAS", "DASHBOARD", "CONTACTO"),
      active = "SILVER ECONOMY"
    ),
    hero = list(
      title_big = "GROW",
      title_highlight = "Economía Plateada",
      subtitle = "con Perspectiva de Género"
    ),
    bullets = list(
      items = c(
        "Uno de cada cuatro dominicanos ya tiene 50 años o más: más de 2,5 millones de personas que están redefiniendo el presente del país.",
        "La población 50+ representa uno de los segmentos de mayor crecimiento, mayor estabilidad de ingresos y mayor acumulación de activos.",
        "Para 2030, una de cada cuatro personas en la República Dominicana tendrá más de 50 años, y para 2050 esa proporción aumentará a una de cada tres."
      )
    ),
    solutions = list(
      title = "Soluciones pensadas para 50+",
      cards = list(
        list(icon_fa = "piggy-bank", text = "Orientación financiera clara y personalizada"),
        list(icon_fa = "chart-column", text = "Planificación de ahorro y metas por etapas"),
        list(icon_fa = "shield-halved", text = "Protección y respaldo para tu tranquilidad"),
        list(icon_fa = "book-open", text = "Educación financiera práctica y comprensible")
      )
    ),
    market = list(
      title = "Un mercado creciente, oportunidades\nreales y un vacío estratégico",
      cards = list(
        list(
          title = "Mercado potencial",
          body = paste(
            "La población 50+ representa uno de los segmentos de mayor crecimiento, mayor estabilidad de ingresos y mayor acumulación de activos.",
            "",
            "No se trata solo de personas mayores; se trata de consumidores activos, con proyectos, decisiones financieras complejas y necesidades específicas.",
            sep = "\n"
          )
        ),
        list(
          title = "Valor social y reputacional",
          body = paste(
            "La economía plateada no es únicamente un motor financiero; también genera impacto social positivo.",
            "",
            "Al ofrecer productos y servicios adaptados, las instituciones pueden promover inclusión, autonomía, educación financiera y calidad de vida, fortaleciendo su reputación e alineación con ODS y criterios ESG.",
            sep = "\n"
          )
        ),
        list(
          title = "Oportunidad de liderazgo",
          body = paste(
            "El mercado financiero nacional aún no cuenta con una institución líder en la agenda del envejecimiento.",
            "",
            "Quien ocupe esta posición primero alcanzará una ventaja competitiva difícil de replicar: ser la marca asociada al cuidado, a la innovación social y al futuro demográfico del país.",
            sep = "\n"
          )
        )
      )
    ),
    quote = list(
      text = "El crecimiento de la población 50+ no es un desafío: es una oportunidad para vivir más años con seguridad, autonomía y propósito."
    ),
    chart = list(
      title = "Tasa de crecimiento (50- vs 50+)",
      subtitle = "Indicador visual: tasa de crecimiento de la población 50+ y 50-."
    ),
    dashboard = list(
      title = "Dashboard interactivo",
      subtitle = "Explora indicadores demográficos por región o provincia. Selecciona territorios en la tabla para resaltarlos en el mapa."
    ),
    contact = list(
      title = "Contáctanos si deseas\nmás información",
      name_placeholder = "Nombre completo",
      email_placeholder = "Correo electrónico",
      button = "Contáctanos",
      footer = "©2026"
    )
  )
}

grow_default_growth_data <- function() {
  data.frame(
    group = rep(c("50-", "50+"), each = 4),
    year  = rep(c(1993, 2002, 2010, 2022), times = 2),
    value = c(1.9, 1.5, 0.9, 0.4, 4.6, 3.7, 3.0, 4.0),
    stringsAsFactors = FALSE
  )
}

grow_img_or_placeholder <- function(src = NULL, alt = "", class = "", placeholder = "IMAGEM (substituir)") {
  if (!is.null(src) && nzchar(src)) {
    tags$img(src = src, alt = alt, class = class)
  } else {
    tags$div(class = paste("grow-img-ph", class), placeholder)
  }
}

grow_check_svg <- function() {
  tags$svg(
    class = "grow-check-svg",
    width = "38", height = "38", viewBox = "0 0 24 24",
    fill = "none", xmlns = "http://www.w3.org/2000/svg",
    tags$path(
      d = "M20 6L9 17l-5-5",
      stroke = "currentColor",
      `stroke-width` = "3.8",
      `stroke-linecap` = "round",
      `stroke-linejoin` = "round"
    )
  )
}

grow_paragraphs <- function(text, p_class = "") {
  if (is.null(text) || !nzchar(text)) return(NULL)
  parts <- strsplit(text, "\n\\s*\n", perl = TRUE)[[1]]
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  lapply(parts, function(p) tags$p(class = p_class, nl2br(p)))
}

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
mod_grow_landing_ui <- function(id,
                                content = grow_default_content(),
                                images = list()) {
  ns <- NS(id)
  
  images <- modifyList(
    list(
      # HERO
      hero_bg = NULL,
      hero_title_img = NULL,
      
      # backgrounds
      world_map_bg = NULL,
      contact_bg = NULL,
      
      # logos e fotos
      logo_ifc = NULL,
      logo_canada = NULL,
      bullets_photo = NULL,
      
      # ícones das 4 soluções
      solution_icons = list("grow/Recursos_GROW-08.png",
                            "grow/Recursos_GROW-09.png",
                            "grow/Recursos_GROW-10.png",
                            "grow/Recursos_GROW-11.png")
    ),
    images
  )
  
  hero_bg_css    <- if (!is.null(images$hero_bg) && nzchar(images$hero_bg)) sprintf("url('%s')", images$hero_bg) else "none"
  world_bg_css   <- if (!is.null(images$world_map_bg) && nzchar(images$world_map_bg)) sprintf("url('%s')", images$world_map_bg) else "none"
  contact_bg_css <- if (!is.null(images$contact_bg) && nzchar(images$contact_bg)) sprintf("url('%s')", images$contact_bg) else "none"
  
  hero_has_custom_bg <- (!is.null(images$hero_bg) && nzchar(images$hero_bg))
  
  css <- "
/* ------------------------------------------------------------
   GROW Landing (escopado)
------------------------------------------------------------ */
.grow-landing{
  --grow-red: #ED2327;
  --grow-navy: #17243e;
  --grow-black: #1d1d1c;
  --grow-ink: #0E0F12;
  --grow-gray: #6F6F6F;
  --grow-light: #F0F2F4;
  --grow-white: #FFFFFF;
  --grow-market-header-h: 104px; /* altura fixa do header vermelho */

  --grow-maxw: 1160px;
  --grow-radius-xl: 26px;

  --grow-hero-bg: none;
  --grow-world-bg: none;
  --grow-contact-bg: none;

  font-family: 'Montserrat', system-ui, -apple-system, Segoe UI, Roboto, Arial, sans-serif;
  color: var(--grow-ink);
}
.grow-landing, .grow-landing *{ box-sizing: border-box; }

.grow-fullbleed{
  width: 100vw;
  margin-left: calc(-50vw + 50%);
}

.grow-container{
  width: min(var(--grow-maxw), 92vw);
  margin: 0 auto;
}

.grow-section{ padding: 72px 0; }

/* ------------------------------------------------------------
   Top NAV
------------------------------------------------------------ */
.grow-nav{
  background: #0C0D10;
  color: #fff;
}
.grow-nav .grow-container{
  display: flex;
  align-items: center;
  justify-content: center;
  gap: 26px;
  height: 56px;
}
.grow-nav a{
  color: rgba(255,255,255,0.86);
  text-decoration: none;
  font-weight: 600;
  letter-spacing: 0.08em;
  font-size: 12px;
  text-transform: uppercase;
  padding: 8px 10px;
  border-radius: 999px;
  transition: all .18s ease;
}
.grow-nav a:hover{ color:#fff; background: rgba(255,255,255,0.10); }
.grow-nav a.is-active{ background: var(--grow-red); color: #fff; }

/* ------------------------------------------------------------
   NAV flutuante (aparece ao passar o mouse no topo)
------------------------------------------------------------ */
.grow-nav-slot{ position: relative; }

.grow-nav-hoverzone{
  position: fixed;
  top: 0;
  left: 0;
  width: 100%;
  height: 14px;
  z-index: 9998;
  background: transparent;
  display: none;
}
.grow-nav-hoverzone.is-on{ display: block; }

.grow-nav.is-floating{
  position: fixed;
  top: 0; left: 0; right: 0;
  width: 100%;
  z-index: 9999;

  transform: translateY(-120%);
  opacity: 0;
  pointer-events: none;
  transition: transform .18s ease, opacity .18s ease;

  box-shadow: 0 10px 22px rgba(0,0,0,0.22);
}
.grow-nav.is-floating.is-revealed,
.grow-nav.is-floating:hover{
  transform: translateY(0%);
  opacity: 1;
  pointer-events: auto;
}

/* fallback para mobile/touch (sem hover): mantém visível quando flutuante */
.grow-nav.is-floating.is-nohover{
  transform: translateY(0%);
  opacity: 1;
  pointer-events: auto;
}
@media (hover: none){
  .grow-nav-hoverzone{ display: none !important; }
}

/* ------------------------------------------------------------
   HERO (RESPONSIVO)
------------------------------------------------------------ */
.grow-hero{
  position: relative;
  min-height: clamp(380px, 62vh, 560px);
  overflow: hidden;
  color: #fff;

  background-image:
    var(--grow-hero-bg),
    linear-gradient(180deg, rgba(140,140,140,1) 0%, rgba(42,42,42,1) 80%, rgba(16,16,16,1) 100%);
  background-size: cover, cover;
  background-position: center, center;
}

.grow-hero::before,
.grow-hero::after{
  content:'';
  position:absolute;
  pointer-events:none;
}
.grow-hero::before{
  inset:-20% -10% auto auto;
  width: 720px;
  height: 720px;
  background:
    linear-gradient(135deg, rgba(255,255,255,0.18) 0%, rgba(255,255,255,0.00) 60%),
    linear-gradient(45deg, rgba(0,0,0,0.25) 0%, rgba(0,0,0,0.00) 60%);
  transform: rotate(18deg);
  border-radius: 28px;
  opacity: .65;
}
.grow-hero::after{
  inset: -10% auto auto -10%;
  width: 520px;
  height: 520px;
  background: linear-gradient(135deg, rgba(255,255,255,0.12), rgba(255,255,255,0));
  transform: rotate(-12deg);
  border-radius: 28px;
  opacity: .55;
}
.grow-hero.has-custom-bg::before,
.grow-hero.has-custom-bg::after{
  display: none;
}

.grow-hero-center{
  position: relative;
  padding: clamp(36px, 7vh, 88px) 0 0;
  text-align: center;
}

/* título em imagem */
.grow-hero-title-img{
  display:flex;
  align-items:center;
  justify-content:center;
  padding: clamp(10px, 2.2vw, 24px) 0;
}
.grow-hero-title-img img{
  display:block;
  width: min(720px, 88vw);
  max-height: clamp(210px, 32vh, 360px);
  height: auto;
  object-fit: contain;
}

/* fallback */
.grow-hero-title{
  font-size: clamp(56px, 7vw, 118px);
  font-weight: 800;
  letter-spacing: 0.02em;
  margin: 0;
  line-height: 1.0;
}
.grow-hero-highlight{
  display: inline-block;
  margin-top: 18px;
  background: var(--grow-red);
  padding: 10px 20px;
  font-size: clamp(26px, 3.2vw, 54px);
  font-weight: 800;
  line-height: 1.1;
}
.grow-hero-subtitle{
  margin-top: 14px;
  font-size: clamp(18px, 2.3vw, 40px);
  font-weight: 700;
  opacity: 0.98;
}

/* logos no rodapé do hero */
.grow-hero-logos{
  position: absolute;
  left: 0; right: 0; bottom: 0;
  background: #060709;
  padding: 22px 0;
}
.grow-hero-logos .grow-container{
  display:flex;
  align-items:center;
  justify-content: space-between;
  gap: 24px;
}
.grow-logo{
  display:flex;
  align-items:center;
  gap: 14px;
  min-height: 44px;
}
.grow-img-ph{
  border: 2px dashed rgba(255,255,255,0.45);
  color: rgba(255,255,255,0.85);
  padding: 10px 14px;
  border-radius: 10px;
  font-weight: 600;
  letter-spacing: 0.02em;
  background: rgba(255,255,255,0.06);
}
.grow-logo img{
  max-height: 50px;
  width: auto;
  display:block;
}

/* ------------------------------------------------------------
   BULLETS + FOTO
------------------------------------------------------------ */
.grow-bullets{ background: #fff; padding: 62px 0 0; }
.grow-bullets-inner{
  display:flex;
  align-items: center;
  justify-content: space-between;
  gap: 48px;
  padding: 20px 35 20px;
}
.grow-bullets-left{ flex: 1.05; }
.grow-bullets-right{ flex: 0.95; display:flex; justify-content:flex-end; }

.grow-bullet{
  display:flex;
  gap: 18px;
  align-items:flex-start;
  margin: 26px 0;
}
.grow-check{
  color: var(--grow-red);
  flex: 0 0 40px;
  width: 40px;
  height: 40px;
  display:flex;
  align-items:center;
  justify-content:center;
  transform: translateY(6px);
}
.grow-bullet-text{
  color: var(--grow-gray);
  font-size: clamp(18px, 1.65vw, 20px);
  line-height: 1.45;
  font-weight: 500;
}

.grow-photo{
  width: min(520px, 42vw);
  border-radius: 0px;
  overflow:hidden;
  display:flex;
  align-items:center;
  justify-content:center;
  background: #ffffff;
}
.grow-photo img{ width: 100%; height: 100%; object-fit: cover; }
.grow-photo .grow-img-ph{
  width: 100%;
  height: 100%;
  border-color: rgba(0,0,0,0.25);
  color: rgba(0,0,0,0.70);
  background: repeating-linear-gradient(
    45deg,
    rgba(0,0,0,0.03),
    rgba(0,0,0,0.03) 12px,
    rgba(0,0,0,0.00) 12px,
    rgba(0,0,0,0.00) 24px
  );
  display:flex;
  align-items:center;
  justify-content:center;
  text-align:center;
  font-size: 14px;
}

/* barra azul + bloco vermelho à direita */
.grow-bullets-accent{
  height: 18px;
  background: var(--grow-navy);
  position: relative;
}
.grow-bullets-accent::after{
  content:'';
  position:absolute;
  top:0; right:0;
  height: 18px;
  width: min(180px, 18vw);
  background: var(--grow-red);
}

/* ------------------------------------------------------------
   SOLUCIONES
------------------------------------------------------------ */
.grow-solutions{ background: #050506; color: #fff; }
.grow-solutions-title{
  text-align:center;
  font-size: clamp(28px, 3.4vw, 46px);
  font-weight: 800;
  margin: 0 0 46px;
}
.grow-sol-grid{
  display:grid;
  grid-template-columns: repeat(4, 1fr);
  gap: 34px;
  align-items: start;
}
.grow-sol-card{ text-align:center; }
.grow-sol-icon{
  width: 140px;
  height: 140px;
  margin: 0 auto 20px;
  border-radius: 999px;
  background: #fff;
  display:flex;
  align-items:center;
  justify-content:center;
}
.grow-sol-icon img{ width: 120px; height: 120px; object-fit: contain; }
.grow-sol-icon i{ font-size: 56px; color: var(--grow-red); }
.grow-sol-text{
  font-size: clamp(16px, 1.55vw, 24px);
  line-height: 1.35;
  color: rgba(255,255,255,0.92);
  font-weight: 500;
}

/* ------------------------------------------------------------
   MERCADO
------------------------------------------------------------ */
.grow-market{
  background: var(--grow-light);
  position: relative;
  overflow:hidden;
}
.grow-market::before{
  content:'';
  position:absolute;
  inset: 0;
  background-image: var(--grow-world-bg);
  background-size: cover;
  background-position: center;
  opacity: 0.10;
  pointer-events:none;
}
.grow-market .grow-container{ position: relative; }

.grow-market-title{
  text-align:center;
  font-size: clamp(28px, 3.5vw, 48px);
  font-weight: 900;
  margin: 0 0 38px;
  line-height: 1.1;
}
.grow-market-grid{
  display:grid;
  grid-template-columns: repeat(3, 1fr);
  gap: 26px;
  align-items: stretch;
}
.grow-market-card{
  background: #fff;
  border-radius: 0px;
  overflow:hidden;
  box-shadow: 0 10px 22px rgba(0,0,0,0.08);
  height: 100%;
  display:flex;
  flex-direction: column;
}
.grow-market-card-header{
  background: var(--grow-red);
  color: #fff;

  /* FIXO e igual em todos os cards */
  height: var(--grow-market-header-h);
  min-height: var(--grow-market-header-h);
  max-height: var(--grow-market-header-h);

  padding: 18px 22px;
  display:flex;
  align-items:center;           /* centraliza verticalmente */
  justify-content:flex-start;

  font-size: clamp(18px, 1.8vw, 28px);
  font-weight: 800;
  line-height: 1.1;

  /* garante que texto “se comporte” */
  white-space: normal;
  overflow-wrap: anywhere;
  word-break: normal;
  hyphens: auto;

  /* evita que o header estoure o layout */
  overflow: hidden;
}
.grow-market-card-body{
  padding: 20px 22px 26px;
  color: var(--grow-gray);
  font-size: clamp(14px, 1.12vw, 18px);
  line-height: 1.55;
  font-weight: 500;
  flex: 1;
}
.grow-market-card-body p{ margin: 0 0 16px 0; }
.grow-market-card-body p:last-child{ margin-bottom: 0; }

/* ------------------------------------------------------------
   QUOTE
------------------------------------------------------------ */
.grow-quote{
  background: var(--grow-navy);
  color: #fff;
  padding: 84px 0;
}
.grow-quote-text{
  text-align:center;
  font-size: clamp(20px, 2.8vw, 44px);
  font-weight: 800;
  line-height: 1.2;
  margin: 0;
}

/* ------------------------------------------------------------
   CHART
------------------------------------------------------------ */
.grow-chart{ background: #fff; border-bottom: 1px solid rgba(0,0,0,0.06); }

.grow-chart-title{
  text-align:center;
  font-size: clamp(28px, 3.2vw, 50px);
  font-weight: 900;
  margin: 0 0 10px;
}
.grow-chart-subtitle{
  text-align:center;
  color: #777;
  font-size: clamp(15px, 1.6vw, 26px);
  font-weight: 500;
  margin: 0 0 38px;
}

/* CARD com mais “respiro” (padding maior e um pouco mais largo) */
.grow-chart-card{
  margin: 0 auto;
  width: min(1180px, 94vw);
  background: #fff;
  border-radius: 32px;
  box-shadow: 0 18px 34px rgba(0,0,0,0.18);
  padding: 56px 64px 44px;
  overflow: hidden;
}

.grow-chart-split{
  display:flex;
  gap: 96px;                /* mais espaço entre 50- e 50+ */
  align-items: stretch;
  justify-content: space-between;
}

.grow-chart-panel{
  flex: 1;
  display:flex;
  flex-direction: column;
}

.grow-chart-panel-title{
  text-align:center;
  font-weight: 900;
  font-size: 28px;
  margin-bottom: 16px;
}

/* --- BARRAS --- */
.grow-bars{
  --grow-year-h: 52px;       /* “faixa” reservada para o ano */
  height: 320px;
  display:grid;
  grid-template-columns: repeat(4, 1fr);
  column-gap: 38px;
  align-items: stretch;
  padding: 0 28px;
  position: relative;
}

/* linha cinza entre barra e ano (igual nos dois painéis) */
.grow-bars::after{
  content:'';
  position:absolute;
  left: 28px;
  right: 28px;
  bottom: var(--grow-year-h);
  height: 1px;               /* mais fino como no mock */
  background: rgba(0,0,0,0.10);
}

/* coluna */
.grow-bar-wrap{
  display:flex;
  flex-direction: column;
  align-items:center;
  min-width: 0;
  height: 100%;
}

/* área de cima: valor + barra */
.grow-bar-top{
  flex: 1;
  width: 100%;
  display:flex;
  flex-direction: column;
  align-items:center;
  justify-content:flex-end;
}

.grow-bar-value{
  font-weight: 900;
  font-size: 30px;
  color: #111;
  text-align:center;
  margin-bottom: 14px;
}

/* barra mais “fina” e com sombra mais leve */
.grow-bar{
  width: 72px;               /* <<< afina aqui */
  max-width: 100%;
  border-radius: 8px;
  box-shadow: 0 10px 16px rgba(0,0,0,0.08);
}
.grow-bar.is-navy{ background: #172642; }
.grow-bar.is-red{ background: var(--grow-red); }

/* ano fica abaixo da linha, alinhado e consistente */
.grow-bar-year{
  height: var(--grow-year-h);
  display:flex;
  align-items:flex-end;
  justify-content:center;
  font-size: 22px;
  color: #222;
  font-weight: 500;
  padding-bottom: 0;
}

/* ------------------------------------------------------------
   Responsivo (chart)
------------------------------------------------------------ */
@media (max-width: 520px){
  .grow-chart-card{ padding: 34px 20px 28px; }
  .grow-chart-split{ gap: 46px; }
  .grow-bars{
    column-gap: 16px;
    padding: 0 10px;
    height: 290px;
    --grow-year-h: 46px;
  }
  .grow-bars::after{ left: 10px; right: 10px; }
  .grow-bar{ width: 56px; }
  .grow-bar-value{ font-size: 24px; }
  .grow-bar-year{ font-size: 18px; }
}

/* ------------------------------------------------------------
   DASHBOARD (Mapa embutido) - identidade/separação visual
------------------------------------------------------------ */
.grow-dashboard{
  position: relative;
  background: linear-gradient(180deg, #ffffff 0%, var(--grow-light) 22%, var(--grow-light) 100%);
}
.grow-dashboard::before{
  content:'';
  position:absolute;
  top:0; left:0; right:0;
  height: 14px;
  background: linear-gradient(90deg, var(--grow-navy), var(--grow-red));
}
.grow-dashboard .grow-container{ position: relative; }

.grow-dashboard-title{
  text-align:center;
  font-size: clamp(28px, 3.2vw, 50px);
  font-weight: 900;
  margin: 0 0 10px;
}
.grow-dashboard-subtitle{
  text-align:center;
  color: #777;
  font-size: clamp(15px, 1.6vw, 22px);
  font-weight: 500;
  margin: 0 0 28px;
}

/* ------------------------------------------------------------
   CONTACT
------------------------------------------------------------ */
.grow-contact{
  background:
    linear-gradient(rgba(20,35,66,0.78), rgba(20,35,66,0.78)),
    var(--grow-contact-bg);
  background-size: cover;
  background-position: center;
  color: #fff;
  padding: 0;
}
.grow-contact-top{ padding: 34px 0 0; }

.grow-contact-logos{
  display:flex;
  align-items:center;
  justify-content: space-between;
  gap: 24px;
}
.grow-contact-logos .grow-logo img{ max-height: 54px; }

.grow-contact-inner{
  padding: 62px 0 56px;
  display:flex;
  align-items:center;
  justify-content: space-between;
  gap: 54px;
}
.grow-contact-title{
  font-size: clamp(26px, 3.0vw, 48px);
  font-weight: 900;
  line-height: 1.1;
  margin: 0;
}

.grow-contact-form{
  width: min(520px, 92vw);
  display:flex;
  flex-direction: column;
  gap: 18px;
  align-items: flex-start;
}
.grow-contact-form .form-group{ margin: 0 !important; width: 100%; }
.grow-contact-form label{ display:none !important; }

.grow-contact-form input{
  width: 100% !important;
  height: 54px;
  border-radius: 6px;
  border: 0;
  padding: 14px 16px;
  font-size: 18px;
  color: #1a1a1a;
  background: #fff;
  outline: none;
  box-shadow: 0 10px 20px rgba(0,0,0,0.20);
}
.grow-contact-form input::placeholder{ color: #8A8A8A; font-weight: 500; }

.grow-btn{
  height: 54px;
  padding: 0 26px;
  border-radius: 6px;
  border: 0;
  background: var(--grow-red);
  color: #fff;
  font-size: 18px;
  font-weight: 800;
  letter-spacing: 0.02em;
  box-shadow: 0 12px 22px rgba(0,0,0,0.22);
  transition: transform .12s ease, filter .12s ease;
}
.grow-btn:hover{ filter: brightness(1.03); transform: translateY(-1px); }
.grow-btn:active{ transform: translateY(0px); }

.grow-footer{
  background: rgba(255,255,255,0.34);
  color: rgba(255,255,255,0.96);
  text-align:center;
  padding: 18px 0;
  font-weight: 600;
}

/* ------------------------------------------------------------
   Responsivo
------------------------------------------------------------ */
@media (max-width: 1100px){
  .grow-sol-grid{ grid-template-columns: repeat(2, 1fr); }
  .grow-market-grid{ grid-template-columns: 1fr; }
  .grow-bullets-inner{ flex-direction: column; align-items: stretch; }
  .grow-bullets-right{ justify-content: center; }
  .grow-photo{ width: min(560px, 92vw); }

  .grow-contact-inner{ flex-direction: column; align-items: flex-start; }
  .grow-contact-form{ align-items: stretch; }

  .grow-chart-split{ flex-direction: column; gap: 42px; }
}
@media (max-width: 980px){
  .grow-market-grid{ grid-template-columns: repeat(2, 1fr); }
}
@media (max-width: 700px){
  .grow-market-grid{ grid-template-columns: 1fr; }
}
@media (max-width: 520px){
  .grow-nav .grow-container{ gap: 8px; flex-wrap: wrap; height: auto; padding: 10px 0; }
  .grow-bars{ column-gap: 16px; }
}
@media (max-width: 900px){
  .grow-landing{ --grow-market-header-h: 96px; }
}
html, body{ overflow-x: hidden; }
@media (max-width: 520px){
  .grow-landing{ --grow-market-header-h: 88px; }}
"

# JS: scroll suave + ativação do item de menu + NAV flutuante (revela no topo)
js <- sprintf("
(function(){
  function ready(fn){
    if(document.readyState !== 'loading') fn();
    else document.addEventListener('DOMContentLoaded', fn);
  }

  ready(function(){
    var rootId = '%s';
    var navId  = '%s';
    var slotId = '%s';
    var hzId   = '%s';

    var root = document.getElementById(rootId);
    if(!root) return;

    var nav  = document.getElementById(navId);
    var slot = document.getElementById(slotId);
    var hz   = document.getElementById(hzId);

    // --- scroll suave + ativação do item de menu
    root.addEventListener('click', function(e){
      var link = e.target.closest('.grow-nav-link');
      if(!link) return;

      e.preventDefault();
      var target = link.getAttribute('data-target');
      if(!target) return;

      var el = document.getElementById(target);
      if(el && el.scrollIntoView){
        el.scrollIntoView({behavior:'smooth', block:'start'});
      }

      root.querySelectorAll('.grow-nav-link').forEach(function(a){ a.classList.remove('is-active'); });
      link.classList.add('is-active');

      // Se o nav estiver flutuante, manter visível por um instante após o clique
      if(nav && nav.classList.contains('is-floating')){
        nav.classList.add('is-revealed');
        window.setTimeout(function(){
          try{
            var hoveringNav = nav.matches(':hover');
            var hoveringHz  = hz ? hz.matches(':hover') : false;
            if(!hoveringNav && !hoveringHz){
              nav.classList.remove('is-revealed');
            }
          }catch(err){}
        }, 1400);
      }
    });

    // --- NAV flutuante com reveal no topo
    if(!nav || !slot || !hz) return;

    var hideTimer = null;

    function setSlotHeight(){
      try{ slot.style.height = nav.offsetHeight + 'px'; }catch(err){}
    }
    function clearSlotHeight(){
      slot.style.height = '';
    }

    function reveal(){
      nav.classList.add('is-revealed');
      if(hideTimer){
        clearTimeout(hideTimer);
        hideTimer = null;
      }
    }
    function scheduleHide(){
      if(hideTimer) clearTimeout(hideTimer);
      hideTimer = setTimeout(function(){
        nav.classList.remove('is-revealed');
      }, 320);
    }

    // Touch/no-hover fallback
    function syncHoverSupport(){
      try{
        var noHover = window.matchMedia && window.matchMedia('(hover: none)').matches;
        if(noHover){
          nav.classList.add('is-nohover');
        }else{
          nav.classList.remove('is-nohover');
        }
      }catch(err){}
    }
    syncHoverSupport();

    hz.addEventListener('mouseenter', reveal);
    hz.addEventListener('mouseleave', scheduleHide);
    nav.addEventListener('mouseenter', reveal);
    nav.addEventListener('mouseleave', scheduleHide);

    function setFloating(on){
      if(on){
        if(!nav.classList.contains('is-floating')){
          nav.classList.add('is-floating');
        }
        hz.classList.add('is-on');
        setSlotHeight();
      }else{
        nav.classList.remove('is-floating');
        nav.classList.remove('is-revealed');
        hz.classList.remove('is-on');
        clearSlotHeight();
      }
    }

    function updateFloating(){
      var trigger = slot.offsetTop + slot.offsetHeight + 6;
      if(window.scrollY > trigger){
        setFloating(true);
      }else{
        setFloating(false);
      }
    }

    window.addEventListener('scroll', updateFloating, {passive:true});
    window.addEventListener('resize', function(){
      syncHoverSupport();
      if(nav.classList.contains('is-floating')){
        setSlotHeight();
      }
      updateFloating();
    });

    updateFloating();
  });
})();
", ns("grow_root"), ns("grow_nav"), ns("nav_slot"), ns("nav_hoverzone"))

# ---- soluções (cards) ----
sol_cards <- lapply(seq_along(content$solutions$cards), function(i) {
  card <- content$solutions$cards[[i]]
  icon_src <- images$solution_icons[[i]] %||% NULL
  
  tags$div(
    class = "grow-sol-card",
    tags$div(
      class = "grow-sol-icon",
      if (!is.null(icon_src) && nzchar(icon_src)) {
        grow_img_or_placeholder(icon_src, alt = paste("Ícone", i))
      } else {
        icon(card$icon_fa %||% "circle-question")
      }
    ),
    tags$div(class = "grow-sol-text", nl2br(card$text %||% ""))
  )
})

# ---- cards Mercado ----
market_cards <- lapply(content$market$cards, function(cd) {
  tags$div(
    class = "grow-market-card",
    tags$div(class = "grow-market-card-header", cd$title %||% ""),
    tags$div(class = "grow-market-card-body", grow_paragraphs(cd$body %||% "", p_class = ""))
  )
})

# ---- bullets ----
bullets_ui <- lapply(content$bullets$items, function(txt) {
  tags$div(
    class = "grow-bullet",
    tags$div(class = "grow-check", grow_check_svg()),
    tags$div(class = "grow-bullet-text", txt)
  )
})

# ---- nav ----
nav_items <- lapply(content$nav$items, function(label) {
  target <- switch(
    label,
    "SILVER ECONOMY" = ns("sec_hero"),
    "SOLUCIONES"     = ns("sec_solutions"),
    "MERCADO"        = ns("sec_market"),
    "CIFRAS"         = ns("sec_chart"),
    "DASHBOARD"      = ns("sec_dashboard"),
    "CONTACTO"       = ns("sec_contact"),
    ns("sec_hero")
  )
  
  a_class <- "grow-nav-link"
  if (!is.null(content$nav$active) && identical(label, content$nav$active)) {
    a_class <- paste(a_class, "is-active")
  }
  
  tags$a(href = "#", class = a_class, `data-target` = target, label)
})

# ---- hero title ----
hero_title_block <- if (!is.null(images$hero_title_img) && nzchar(images$hero_title_img)) {
  tags$div(
    class = "grow-hero-title-img",
    grow_img_or_placeholder(images$hero_title_img, alt = "GROW - Economía Plateada - con Perspectiva de Género")
  )
} else {
  tagList(
    tags$h1(class = "grow-hero-title", content$hero$title_big %||% "GROW"),
    tags$div(class = "grow-hero-highlight", content$hero$title_highlight %||% "Economía Plateada"),
    tags$div(class = "grow-hero-subtitle", content$hero$subtitle %||% "con Perspectiva de Género")
  )
}

# ---- IMPORTANTE: precisa existir no projeto a função mapa_ui() (R/mod_mapa.R) ----
# O módulo landing apenas chama o UI. O server chama mapa_server().
tagList(
  singleton(
    tags$head(
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Montserrat:wght@300;400;500;600;700;800;900&display=swap"
      ),
      tags$style(HTML(css)),
      tags$script(HTML(js))
    )
  ),
  
  tags$div(
    id = ns("grow_root"),
    class = "grow-landing grow-fullbleed",
    style = sprintf("--grow-hero-bg:%s; --grow-world-bg:%s; --grow-contact-bg:%s;",
                    hero_bg_css, world_bg_css, contact_bg_css),
    
    # zona de hover invisível (só aparece/atua quando o nav fica flutuante)
    tags$div(id = ns("nav_hoverzone"), class = "grow-nav-hoverzone"),
    
    # slot do nav (evita “pulo” quando vira position:fixed)
    tags$div(
      id = ns("nav_slot"),
      class = "grow-nav-slot",
      tags$div(
        id = ns("grow_nav"),
        class = "grow-nav",
        tags$div(class = "grow-container", nav_items)
      )
    ),
    
    # HERO
    tags$section(
      id = ns("sec_hero"),
      class = paste("grow-hero", if (hero_has_custom_bg) "has-custom-bg" else ""),
      tags$div(class = "grow-container grow-hero-center", hero_title_block),
      tags$div(
        class = "grow-hero-logos",
        tags$div(
          class = "grow-container",
          tags$div(class = "grow-logo", grow_img_or_placeholder(images$logo_ifc, alt = "IFC", placeholder = "LOGO IFC")),
          tags$div(class = "grow-logo", grow_img_or_placeholder(images$logo_canada, alt = "Canada", placeholder = "LOGO CANADA"))
        )
      )
    ),
    
    # BULLETS
    tags$section(
      class = "grow-bullets",
      tags$div(
        class = "grow-container",
        tags$div(
          class = "grow-bullets-inner",
          tags$div(class = "grow-bullets-left", bullets_ui),
          tags$div(
            class = "grow-bullets-right",
            tags$div(class = "grow-photo",
                     grow_img_or_placeholder(images$bullets_photo, alt = "Foto 50+", placeholder = "FOTO 50+"))
          )
        )
      ),
      tags$div(class = "grow-bullets-accent")
    ),
    
    # SOLUCIONES
    tags$section(
      id = ns("sec_solutions"),
      class = "grow-section grow-solutions",
      tags$div(
        class = "grow-container",
        tags$h2(class = "grow-solutions-title", content$solutions$title %||% ""),
        tags$div(class = "grow-sol-grid", sol_cards)
      )
    ),
    
    # MERCADO
    tags$section(
      id = ns("sec_market"),
      class = "grow-section grow-market",
      tags$div(
        class = "grow-container",
        tags$h2(class = "grow-market-title", nl2br(content$market$title %||% "")),
        tags$div(class = "grow-market-grid", market_cards)
      )
    ),
    
    # QUOTE
    tags$section(
      class = "grow-quote",
      tags$div(class = "grow-container",
               tags$p(class = "grow-quote-text", content$quote$text %||% ""))
    ),
    
    # CHART
    tags$section(
      id = ns("sec_chart"),
      class = "grow-section grow-chart",
      tags$div(
        class = "grow-container",
        tags$h2(class = "grow-chart-title", content$chart$title %||% ""),
        tags$p(class = "grow-chart-subtitle", content$chart$subtitle %||% "")
      ),
      tags$div(class = "grow-chart-card", uiOutput(ns("growth_chart_ui")))
    ),
    
    # DASHBOARD (Mapa)
    tags$section(
      id = ns("sec_dashboard"),
      class = "grow-section grow-dashboard",
      tags$div(
        class = "grow-container",
        tags$h2(class = "grow-dashboard-title", content$dashboard$title %||% "Dashboard"),
        tags$p(class = "grow-dashboard-subtitle", content$dashboard$subtitle %||% ""),
        # mapa UI (sem hero interno)
        mapa_ui(ns("mapa"), show_hero = FALSE)
      )
    ),
    
    # CONTACTO
    tags$section(
      id = ns("sec_contact"),
      class = "grow-contact",
      tags$div(
        class = "grow-contact-top",
        tags$div(
          class = "grow-container",
          tags$div(
            class = "grow-contact-logos",
            tags$div(class = "grow-logo", grow_img_or_placeholder(images$logo_ifc, alt = "IFC", placeholder = "LOGO IFC")),
            tags$div(class = "grow-logo", grow_img_or_placeholder(images$logo_canada, alt = "Canada", placeholder = "LOGO CANADA"))
          )
        )
      ),
      
      tags$div(
        class = "grow-container grow-contact-inner",
        tags$h2(class = "grow-contact-title", nl2br(content$contact$title %||% "")),
        tags$div(
          class = "grow-contact-form",
          textInput(ns("contact_name"), label = NULL,
                    placeholder = content$contact$name_placeholder %||% "Nombre completo"),
          textInput(ns("contact_email"), label = NULL,
                    placeholder = content$contact$email_placeholder %||% "Correo electrónico"),
          actionButton(ns("contact_submit"),
                       content$contact$button %||% "Contáctanos",
                       class = "grow-btn")
        )
      ),
      
      tags$div(class = "grow-footer", content$contact$footer %||% "©2026")
    )
  )
)
}

# ------------------------------------------------------------
# SERVER
# ------------------------------------------------------------
mod_grow_landing_server <- function(id,
                                    growth_data = NULL,
                                    map_adm1 = NULL,
                                    map_adm2 = NULL,
                                    on_contact = NULL) {
  moduleServer(id, function(input, output, session) {
    
    # ---- inicia dashboard do mapa (precisa do R/mod_mapa.R) ----
    # Aceita sf direto ou reactive(sf)
    mapa_server("mapa", adm1 = map_adm1, adm2 = map_adm2)
    
    # ---- dados do chart ----
    growth_df <- reactive({
      df <- NULL
      if (is.null(growth_data)) {
        df <- grow_default_growth_data()
      } else if (inherits(growth_data, "reactive")) {
        df <- growth_data()
      } else {
        df <- growth_data
      }
      
      req_cols <- c("group", "year", "value")
      validate(
        need(is.data.frame(df), "growth_data precisa ser um data.frame (ou reactive(data.frame))."),
        need(all(req_cols %in% names(df)), paste("growth_data precisa ter colunas:", paste(req_cols, collapse = ", ")))
      )
      df
    })
    
    fmt_pct <- function(x) {
      s <- format(round(x, 1), nsmall = 1, decimal.mark = ",")
      paste0(s, "%")
    }
    
    output$growth_chart_ui <- renderUI({
      df <- growth_df()
      
      # um pouco mais alto pra dar “respiro” como no mock
      max_height <- 210
      
      max_global <- max(df$value, na.rm = TRUE)
      if (!is.finite(max_global) || max_global <= 0) max_global <- 1
      
      make_panel <- function(group_label, bar_class) {
        d <- df[df$group == group_label, , drop = FALSE]
        d <- d[order(d$year), , drop = FALSE]
        
        bars <- lapply(seq_len(nrow(d)), function(i) {
          v <- d$value[i]
          y <- d$year[i]
          h <- if (is.finite(v)) round((v / max_global) * max_height) else 0
          
          tags$div(
            class = "grow-bar-wrap",
            # topo: valor + barra (fica acima da linha)
            tags$div(
              class = "grow-bar-top",
              tags$div(class = "grow-bar-value", fmt_pct(v)),
              tags$div(class = paste("grow-bar", bar_class), style = sprintf("height:%dpx;", h))
            ),
            # ano: fica abaixo da linha
            tags$div(class = "grow-bar-year", as.character(y))
          )
        })
        
        tagList(
          tags$div(class = "grow-chart-panel-title", group_label),
          tags$div(class = "grow-bars", bars)
        )
      }
      
      tags$div(
        class = "grow-chart-split",
        tags$div(class = "grow-chart-panel", make_panel("50-", "is-navy")),
        tags$div(class = "grow-chart-panel", make_panel("50+", "is-red"))
      )
    })
    
    
    # ---- contato ----
    submission <- reactiveVal(NULL)
    
    observeEvent(input$contact_submit, {
      name <- trimws(input$contact_name %||% "")
      email <- trimws(input$contact_email %||% "")
      
      submission(list(name = name, email = email, ts = Sys.time()))
      
      if (is.function(on_contact)) {
        try(on_contact(name = name, email = email, ts = Sys.time(), session = session), silent = TRUE)
      }
      
      showNotification("Dados enviados! (handler placeholder no módulo)", type = "message", duration = 4)
    })
    
    list(
      submission = submission,
      growth_data = growth_df
    )
  })
}
