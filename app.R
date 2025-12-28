library(shiny)

source("R/data_load.R")
source("R/mod_mapa.R")
source("R/mod_grow_landing.R")

# ---- Carrega shapes (sf) de forma robusta ----
shapes <- load_admin_shapes(data_dir = "data")

ui <- fluidPage(
  mod_grow_landing_ui(
    "grow",
    images = list(
      hero_title_img = "grow/Recursos GROW-04.png",
      hero_bg        = "grow/Recursos GROW_Mesa de trabajo 1 copia.png",
      logo_ifc       = "grow/Recursos GROW-05.png",
      logo_canada    = "grow/Recursos GROW-06.png",
      bullets_photo  = "grow/Recursos GROW-07.png",
      solution_icons = list(
        "grow/Recursos_GROW-08.png",
        "grow/Recursos GROW-09.png",
        "grow/Recursos GROW-10.png",
        "grow/Recursos GROW-11.png"
      ),
      contact_bg     = "grow/Recursos GROW-12.png",
      world_map_bg   = "grow/Recursos GROW-03.png"
    )
  )
)

server <- function(input, output, session) {
  mod_grow_landing_server(
    "grow",
    # Shapes entram aqui e o módulo landing repassa pro mapa internamente
    map_adm1 = shapes$adm1,
    map_adm2 = shapes$adm2,
    
    on_contact = function(name, email, ts, session) {
      message("Contato recebido: ", name, " / ", email, " / ", ts)
      # aqui você pode escrever em banco, enviar e-mail, etc.
    }
  )
}

shinyApp(ui, server)
