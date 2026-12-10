# ============================================================================
# DATAQUEST 2026 — FINAL REPRODUCIBLE R ANALYSIS
# When Fewer Children Are Born, Can Migration Sustain Population Size?
# ============================================================================
# OBJETIVO: reproducir SOLO las siete graficas de la presentacion adjunta
# y exportar las tablas / comprobaciones que necesita la seccion Results.
# NO ejecuta Machine Learning: ese experimento corresponde al script Python.
#
# IMAGENES PARA EL PPTX (en orden de aparicion):
#   18_fertility_continents_and_countries
#   01_countries_migration_offsets_decline
#   02_top_net_migration_during_natural_decline_2023
#   04_natural_change_and_net_migration_by_income
#   09_migrant_stocks_share_by_income
#   13_population_with_without_migration_by_income
#   12_projected_population_gap_2050
#
# Requiere los cinco archivos originales en UNA misma carpeta:
#   WPP2024_Demographic_Indicators_Medium_csv.gz   (o sin extension, _csv)
#   WPP2024_Demographic_Indicators_OtherVariants_csv.gz
#   CLASS_2026_10_08.xlsx
#   undesa_pd_2024_ims_stock_by_sex_and_origin.xlsx
#   undesa_pd_2024_ims_stock_by_sex_and_destination.xlsx
# Tambien se aceptan archivos Excel con sufijo (1) al descargarlos.
#
# Modo de uso en RStudio:
#   source(file.choose()) # seleccionar ESTE archivo R
# Si los datos estan en una carpeta distinta, editar ruta_datos abajo.
# NOTA: historico <=2023; >=2024 proyecciones oficiales WPP.
# Todas las figuras tienen textos en ingles para el video y el articulo.
# ============================================================================

# 0. CONFIGURACION ------------------------------------------------------------
paquetes <- c('readr','readxl','dplyr','tidyr','ggplot2','scales',
              'forcats','countrycode','patchwork')
faltantes <- setdiff(paquetes, rownames(utils::installed.packages()))
if(length(faltantes)>0L) utils::install.packages(faltantes,repos='https://cloud.r-project.org')
invisible(lapply(paquetes, library, character.only=TRUE))

# Cambia esta linea por una ruta absoluta si la deteccion automatica falla:
ruta_datos <- NA_character_

medium_name <- 'WPP2024_Demographic_Indicators_Medium_csv.gz'
find_here <- function(folder, fname, optional=FALSE) {
  matches <- list.files(folder, full.names=TRUE)
  exact <- matches[basename(matches)==fname]
  if(length(exact)>0) return(exact[[1]])
  base <- sub('\\.xlsx$','',fname)
  if(grepl('\\.xlsx$',fname)) {
    altern <- matches[grepl(paste0('^',base,'(\\([0-9]+\\))?\\.xlsx$'),basename(matches))]
    if(length(altern)>0) return(altern[[1]])
  }
  if(optional) return(NA_character_)
  stop('Missing file: ',fname,' in ',folder,call.=FALSE)
}
possible_dirs <- unique(path.expand(c(getwd(),'~/Downloads','~/Descargas',
                                     '~/Desktop','~/Escritorio')))
if(is.na(ruta_datos)) {
  candidate <- possible_dirs[vapply(possible_dirs, function(d) {
    file.exists(file.path(d,medium_name)) ||
      file.exists(file.path(d,'WPP2024_Demographic_Indicators_Medium_csv'))
  },logical(1))]
  if(length(candidate)) ruta_datos <- candidate[[1]]
  else if(interactive()) {
    message('Select the WPP Medium CSV or CSV.GZ file in the file dialog.')
    ruta_datos <- dirname(file.choose())
  } else stop('Set ruta_datos to the folder containing the datasets.')
}
ruta_datos <- normalizePath(ruta_datos,mustWork=TRUE)
medium_path <- if(file.exists(file.path(ruta_datos,medium_name))) {
  file.path(ruta_datos,medium_name)
} else find_here(ruta_datos,'WPP2024_Demographic_Indicators_Medium_csv')
other_path <- find_here(ruta_datos,'WPP2024_Demographic_Indicators_OtherVariants_csv.gz')
class_path <- find_here(ruta_datos,'CLASS_2026_10_08.xlsx')
origin_path <- find_here(ruta_datos,'undesa_pd_2024_ims_stock_by_sex_and_origin.xlsx')
dest_path <- find_here(ruta_datos,'undesa_pd_2024_ims_stock_by_sex_and_destination.xlsx')

ruta_salida <- file.path(ruta_datos,'DataQuest_FINAL')
ruta_fig <- file.path(ruta_salida,'figures_presentation')
ruta_tab <- file.path(ruta_salida,'tables_article')
dir.create(ruta_fig,recursive=TRUE,showWarnings=FALSE)
dir.create(ruta_tab,recursive=TRUE,showWarnings=FALSE)
message('Reading input files from: ',ruta_datos)

exportar <- function(fig, nombre, width=11, height=6.5) {
  print(fig) # Se muestra en RStudio > Plots incluso dentro de source()
  ggplot2::ggsave(file.path(ruta_fig,paste0(nombre,'.png')),
                  plot=fig,width=width,height=height,dpi=320,bg='white',limitsize=FALSE)
  ggplot2::ggsave(file.path(ruta_fig,paste0(nombre,'.pdf')),
                  plot=fig,width=width,height=height,bg='white',limitsize=FALSE)
  message('Figure saved: ',nombre)
}
save_table <- function(data,name) {
  readr::write_csv(data,file.path(ruta_tab,paste0(name,'.csv')),na='')
}

# 1. CARGA, DEPURACION Y DEFINICIONES ----------------------------------------
required_wpp <- c('LocID','ISO3_code','Location','LocTypeName','Time',
                   'TPopulation1July','NatChange','NetMigrations','PopChange','TFR')
wpp_raw <- readr::read_csv(medium_path,show_col_types=FALSE,progress=FALSE,
                            col_select=dplyr::all_of(required_wpp))
stopifnot(all(required_wpp %in% names(wpp_raw)))
wpp <- wpp_raw |>
  dplyr::filter(LocTypeName=='Country/Area',!is.na(ISO3_code),ISO3_code!='',
                Time>=1950,Time<=2100) |>
  dplyr::mutate(Time=as.integer(Time),LocID=as.integer(LocID))
if(anyDuplicated(wpp[c('ISO3_code','Time')])) stop('Duplicated country-year observations in WPP.')
rm(wpp_raw)

wb <- readxl::read_excel(class_path,sheet='List of economies') |>
  dplyr::transmute(ISO3_code=as.character(Code),
    income_detail=as.character(`Income group`),
    income=dplyr::case_when(
      income_detail=='Low income' ~ 'Low income',
      income_detail %in% c('Lower middle income','Upper middle income') ~ 'Middle income',
      income_detail=='High income' ~ 'High income',TRUE ~ NA_character_)) |>
  dplyr::distinct(ISO3_code,.keep_all=TRUE)

wpp <- wpp |>
  dplyr::left_join(wb,by='ISO3_code') |>
  dplyr::mutate(
    income=factor(income,levels=c('Low income','Middle income','High income')),
    continent=countrycode::countrycode(ISO3_code,'iso3c','continent',warn=FALSE),
    continent=dplyr::recode(as.character(continent),
      'North America'='Americas','South America'='Americas',.default=as.character(continent)),
    period=if_else(Time<=2023,'Historical estimate','WPP projection'),
    # Las tres variables del balance estan en MILES de personas
    category=dplyr::case_when(
      NatChange<0 & NetMigrations>0 & PopChange>=0 ~ 'Full offset',
      NatChange<0 & NetMigrations>0 & PopChange<0 ~ 'Partial offset',
      TRUE ~ 'Other'),
    mci=if_else(NatChange<0 & NetMigrations>0,
                NetMigrations/abs(NatChange),NA_real_))

# Datos realmente presentes en 2023; NO extrapolar cobertura.
coverage <- wpp |>
  dplyr::filter(Time %in% c(2023,2024,2030,2050)) |>
  dplyr::group_by(Time,period) |>
  dplyr::summarise(country_areas=dplyr::n_distinct(ISO3_code),
    with_income=sum(!is.na(income)),natural_decline=sum(NatChange<0,na.rm=TRUE),
    full_offset=sum(category=='Full offset',na.rm=TRUE),
    partial_offset=sum(category=='Partial offset',na.rm=TRUE),.groups='drop')
save_table(coverage,'A01_sample_and_compensation_counts')
print(coverage)

# Comprobacion contable: pueden existir pequenas diferencias por redondeo.
accounting <- wpp |>
  dplyr::mutate(error_thousand=PopChange-NatChange-NetMigrations) |>
  dplyr::group_by(Time) |>
  dplyr::summarise(n_observations=sum(!is.na(error_thousand)),
    max_abs_error_thousand=max(abs(error_thousand),na.rm=TRUE),
    .groups='drop')
save_table(accounting,'A02_demographic_accounting_checks')

# Tabla de respaldo por pais: TODOS los casos historicos 2023.
country_2023 <- wpp |>
  dplyr::filter(Time==2023) |>
  dplyr::transmute(ISO3_code,Country=Location,Income=income,
    Population_persons=TPopulation1July*1000,
    Natural_change_persons=NatChange*1000,
    Net_migration_persons=NetMigrations*1000,
    Population_change_persons=PopChange*1000,
    MCI=mci,Classification=category)
save_table(country_2023,'A03_country_results_2023_ALL')

# Comprobacion sensible: filtros SOLO para la tabla de sensibilidad y graficas;
# no afectan conteos mundiales.
sensitivity <- tidyr::expand_grid(min_natural_decline_thousands=c(0,5,10,20)) |>
  dplyr::mutate(stats=lapply(min_natural_decline_thousands,function(th) {
    x <- wpp |>
      dplyr::filter(Time==2023,TPopulation1July>=1000,
        NatChange<0,NetMigrations>0,abs(NatChange)>=th)
    data.frame(eligible=nrow(x),full=sum(x$category=='Full offset'),
               partial=sum(x$category=='Partial offset'))
  })) |>
  tidyr::unnest(stats)
save_table(sensitivity,'A04_MCI_sensitivity_by_decline_threshold')

# Tabla explicativa de cuatro paises para Results del articulo.
examples <- wpp |>
  dplyr::filter(Time==2023, ISO3_code %in% c('DEU','ESP','ITA','JPN')) |>
  dplyr::transmute(Country=Location,ISO3_code,
    Natural_change_thousands=NatChange,Net_migration_thousands=NetMigrations,
    Population_change_thousands=PopChange,MCI=round(mci,3),Class=category)
save_table(examples,'A05_Germany_Spain_Italy_Japan_MCI')

# 2. FIGURA DE FECUNDIDAD (SLIDE 2) ------------------------------------------
# Reproduce la disposicion de la PRESENTACION: 2 columnas, 3 filas
# (Africa, Americas / Asia, Europe / Oceania, espacio vacio).
# Cada panel tiene etiquetas de anos visibles.
fert <- wpp |>
  dplyr::filter(!is.na(continent),continent %in% c('Africa','Americas','Asia','Europe','Oceania'),
    !is.na(TFR),!is.na(TPopulation1July),TPopulation1July>0) |>
  dplyr::mutate(continent=factor(continent,
    levels=c('Africa','Americas','Asia','Europe','Oceania')))
fert_trend <- fert |>
  dplyr::group_by(continent,Time) |>
  dplyr::summarise(TFR_weighted=weighted.mean(TFR,w=TPopulation1July),
    n_countries=dplyr::n_distinct(ISO3_code),.groups='drop')
save_table(fert_trend,'F18_continental_weighted_TFR_1950_2100')
continent_colors <- c(Africa='#C77932',Americas='#1A8C8A',Asia='#6656A6',
                      Europe='#C05264',Oceania='#3175A8')
make_fert_panel <- function(cont) {
  dat <- dplyr::filter(fert,continent==cont)
  av <- dplyr::filter(fert_trend,continent==cont)
  ggplot2::ggplot() +
    ggplot2::geom_line(data=dplyr::filter(dat,Time<=2023),
      ggplot2::aes(Time,TFR,group=ISO3_code),
      color='#74818A',alpha=.12,linewidth=.28) +
    ggplot2::geom_line(data=dplyr::filter(dat,Time>=2023),
      ggplot2::aes(Time,TFR,group=ISO3_code),
      color='#74818A',alpha=.09,linewidth=.28,linetype='dashed') +
    ggplot2::geom_hline(yintercept=2.1,color='#B76565',linewidth=.45,linetype='longdash') +
    ggplot2::geom_vline(xintercept=2023.5,color='#6F7581',linewidth=.4,linetype='dotted') +
    ggplot2::geom_line(data=dplyr::filter(av,Time<=2023),
      ggplot2::aes(Time,TFR_weighted),color=continent_colors[[cont]],linewidth=1.4) +
    ggplot2::geom_line(data=dplyr::filter(av,Time>=2023),
      ggplot2::aes(Time,TFR_weighted),color=continent_colors[[cont]],linewidth=1.4,
      linetype='dashed') +
    ggplot2::scale_x_continuous(limits=c(1950,2100),
      breaks=c(1950,2000,2025,2050,2100),
      expand=ggplot2::expansion(mult=c(.01,.01))) +
    ggplot2::scale_y_continuous(breaks=c(0,2,4,6,8)) +
    ggplot2::coord_cartesian(ylim=c(0,9)) +
    ggplot2::labs(title=cont,x=NULL,y=NULL) +
    ggplot2::theme_minimal(base_size=11) +
    ggplot2::theme(plot.title=ggplot2::element_text(face='bold',hjust=.5,size=15),
      panel.grid.minor=ggplot2::element_blank(),
      panel.grid.major.x=ggplot2::element_blank(),
      axis.text.x=ggplot2::element_text(size=9),
      axis.text.y=ggplot2::element_text(size=9),
      plot.margin=ggplot2::margin(8,9,12,9))
}
# Patchwork: 2 x 3 con cada eje x dibujado de manera independiente.
f18 <- (make_fert_panel('Africa') | make_fert_panel('Americas')) /
       (make_fert_panel('Asia') | make_fert_panel('Europe')) /
       (make_fert_panel('Oceania') | patchwork::plot_spacer())
f18 <- f18 +
  patchwork::plot_annotation(
    title='Fertility is declining across all continents',
    subtitle='Individual countries (light grey) and population-weighted continental trends (bold)',
    caption=paste0('Source: UN DESA, WPP 2024 (Medium). Continental lines are descriptive ',
      'population-weighted mean TFRs, not official regional TFRs.\n',
      'Solid: estimates through 2023 | Dashed: projections from 2024 | 2.1: approximate replacement level.'),
    theme=ggplot2::theme(
      plot.title=ggplot2::element_text(face='bold',size=21),
      plot.subtitle=ggplot2::element_text(size=12,color='#53616A'),
      plot.caption=ggplot2::element_text(size=9,color='#53616A',hjust=0),
      plot.margin=ggplot2::margin(20,26,18,26)))
exportar(f18,'18_fertility_continents_and_countries',width=14,height=9)

# 3. COMPENSACION MIGRATORIA (SLIDE 3: DOS FIGURAS) --------------------------
comp_counts <- wpp |>
  dplyr::filter(Time>=1990,Time<=2050,category %in% c('Full offset','Partial offset')) |>
  dplyr::count(Time,period,category,name='countries') |>
  dplyr::mutate(category=factor(category,levels=c('Full offset','Partial offset')),
    period=factor(period,levels=c('Historical estimate','WPP projection')))
save_table(comp_counts,'F01_compensation_count_series_1990_2050')
f01 <- ggplot2::ggplot(comp_counts,
  ggplot2::aes(Time,countries,color=category,linetype=period)) +
  ggplot2::geom_line(linewidth=1.0) +
  ggplot2::geom_vline(xintercept=2023.5,linetype='dotted',linewidth=.5) +
  ggplot2::scale_color_manual(values=c('Full offset'='#F87870','Partial offset'='#04B8C1'))+
  ggplot2::scale_linetype_manual(values=c('Historical estimate'='solid','WPP projection'='dashed'))+
  ggplot2::labs(title='Countries where migration offsets natural population decline',
    subtitle='Full: no population decline; partial: migration reduces the loss',
    x='Year',y='Number of countries or areas',color=NULL,linetype=NULL)+
  ggplot2::theme_minimal(base_size=12)+
  ggplot2::theme(plot.title=ggplot2::element_text(face='bold',size=17),
    panel.grid.minor=ggplot2::element_blank(),legend.position='bottom')
exportar(f01,'01_countries_migration_offsets_decline',width=11,height=6.5)

rank2023 <- wpp |>
  dplyr::filter(Time==2023,category %in% c('Full offset','Partial offset')) |>
  dplyr::slice_max(NetMigrations,n=18,with_ties=FALSE) |>
  dplyr::mutate(Country=forcats::fct_reorder(Location,NetMigrations),
                category=factor(category,levels=c('Full offset','Partial offset')))
save_table(rank2023 |>
  dplyr::transmute(ISO3_code,Country=as.character(Country),Net_migration_thousands=NetMigrations,
    Natural_change_thousands=NatChange,Population_change_thousands=PopChange,
    MCI=mci,Classification=as.character(category)),
  'F02_top_18_net_migration_2023')
f02 <- ggplot2::ggplot(rank2023,
   ggplot2::aes(NetMigrations/1000,Country,fill=category)) +
  ggplot2::geom_col(width=.90)+
  ggplot2::scale_fill_manual(values=c('Full offset'='#F87870','Partial offset'='#04B8C1'))+
  ggplot2::labs(title='Countries with the largest positive net migration during natural decline: 2023',
    subtitle='Annual net migration; millions of people',
    x='Net migration (millions)',y=NULL,fill=NULL)+
  ggplot2::theme_minimal(base_size=12)+
  ggplot2::theme(plot.title=ggplot2::element_text(face='bold'),
    panel.grid.minor=ggplot2::element_blank(),legend.position='bottom')
exportar(f02,'02_top_net_migration_during_natural_decline_2023',width=10,height=7)

# 4. GRUPOS DE INGRESO (SLIDE 4: DOS FIGURAS) -------------------------------
income_flows <- wpp |>
  dplyr::filter(Time>=1990,Time<=2050,!is.na(income)) |>
  dplyr::group_by(income,Time) |>
  dplyr::summarise(Natural_change_millions=sum(NatChange,na.rm=TRUE)/1000,
    Net_migration_millions=sum(NetMigrations,na.rm=TRUE)/1000,
    n_countries=dplyr::n_distinct(ISO3_code),.groups='drop')
save_table(income_flows,'F04_natural_change_net_migration_income_1990_2050')
income_flows_long <- income_flows |>
  tidyr::pivot_longer(c(Natural_change_millions,Net_migration_millions),
    names_to='indicator',values_to='millions') |>
  dplyr::mutate(indicator=dplyr::recode(indicator,
    Natural_change_millions='Natural change',Net_migration_millions='Net migration'))
f04 <- ggplot2::ggplot(income_flows_long,
   ggplot2::aes(Time,millions,color=indicator)) +
  ggplot2::geom_line(linewidth=.9) +
  ggplot2::geom_vline(xintercept=2023.5,linetype='dotted') +
  ggplot2::facet_wrap(~income,scales='free_y',nrow=1) +
  ggplot2::scale_color_manual(values=c('Natural change'='#F87870','Net migration'='#04B8C1')) +
  ggplot2::labs(title='Natural change and net migration by income group',
    subtitle='Groups use the fixed World Bank 2026 income classification',
    x='Year',y='Millions of people per year',color=NULL) +
  ggplot2::theme_minimal(base_size=12)+
  ggplot2::theme(plot.title=ggplot2::element_text(face='bold'),
    panel.grid.minor=ggplot2::element_blank(),legend.position='bottom')
exportar(f04,'04_natural_change_and_net_migration_by_income',width=12,height=7)

# Stocks: los Excel poseen en hoja 'Table 1' las columnas
# B: Pais, E: LocID, F:M: ambos sexos 1990,1995,...,2020,2024.
# Numeros absolutos de personas, NO miles.
leer_stock <- function(path) {
  raw <- suppressMessages(readxl::read_excel(path,sheet='Table 1',
                                             skip=11,col_names=FALSE))
  stopifnot(ncol(raw)>=13)
  dat <- raw[,c(2,5,6:13)]
  names(dat) <- c('Country','LocID',paste0('stock_',c(seq(1990,2020,5),2024)))
  dat |>
    dplyr::mutate(LocID=suppressWarnings(as.integer(LocID)),
      dplyr::across(dplyr::starts_with('stock_'),
        ~suppressWarnings(as.numeric(.x)))) |>
    dplyr::filter(!is.na(LocID)) |>
    tidyr::pivot_longer(dplyr::starts_with('stock_'),
       names_to='year',values_to='persons') |>
    dplyr::mutate(Time=as.integer(sub('stock_','',year))) |>
    dplyr::group_by(LocID,Time) |>
    dplyr::summarise(persons=dplyr::first(persons),.groups='drop')
}
origin <- leer_stock(origin_path) |> dplyr::rename(emigrants=persons)
dest <- leer_stock(dest_path) |> dplyr::rename(immigrants=persons)
stocks <- wpp |>
  dplyr::filter(Time %in% c(seq(1990,2020,5),2024)) |>
  dplyr::left_join(origin,by=c('LocID','Time')) |>
  dplyr::left_join(dest,by=c('LocID','Time'))
save_table(stocks |>
  dplyr::transmute(ISO3_code,Country=Location,Time,Income=income,
    Population_persons=TPopulation1July*1000,Emigrant_stock_persons=emigrants,
    Immigrant_stock_persons=immigrants),
  'A06_migrant_stock_join_country_year')

# Agregacion: cada ratio usa solo paises con stock valido de ese TIPO.
stock_ratios <- stocks |>
  dplyr::filter(!is.na(income)) |>
  dplyr::group_by(income,Time) |>
  dplyr::summarise(
    stock_emigrants=sum(emigrants,na.rm=TRUE),
    population_emigrant_coverage=sum(if_else(!is.na(emigrants),
       TPopulation1July*1000,0),na.rm=TRUE),
    n_emigrant_countries=sum(!is.na(emigrants)),
    stock_immigrants=sum(immigrants,na.rm=TRUE),
    population_immigrant_coverage=sum(if_else(!is.na(immigrants),
       TPopulation1July*1000,0),na.rm=TRUE),
    n_immigrant_countries=sum(!is.na(immigrants)),
    .groups='drop') |>
  dplyr::mutate(
    emigrant_pct=if_else(population_emigrant_coverage>0,
      100*stock_emigrants/population_emigrant_coverage,NA_real_),
    immigrant_pct=if_else(population_immigrant_coverage>0,
      100*stock_immigrants/population_immigrant_coverage,NA_real_))
save_table(stock_ratios,'F09_migrant_stocks_share_income_1990_2024')
stock_long <- stock_ratios |>
  tidyr::pivot_longer(c(emigrant_pct,immigrant_pct),names_to='metric',values_to='percent') |>
  dplyr::mutate(metric=factor(dplyr::recode(metric,
    emigrant_pct='Emigrants / resident population',
    immigrant_pct='Immigrants / destination population'),
    levels=c('Emigrants / resident population','Immigrants / destination population')))
f09 <- ggplot2::ggplot(stock_long,
  ggplot2::aes(Time,percent,color=income)) +
  ggplot2::geom_line(linewidth=1)+ggplot2::geom_point(size=1.6)+
  ggplot2::facet_wrap(~metric,scales='free_y',nrow=1)+
  ggplot2::scale_color_manual(values=c('Low income'='#F87870',
    'Middle income'='#00B94E','High income'='#6198F9'))+
  ggplot2::labs(title='International migrant stocks as a share of population, by income',
    subtitle='Migrant stocks 1990–2024; fixed WB 2026 income groups',
    x='Year',y='Percent',color='Income group')+
  ggplot2::theme_minimal(base_size=12)+
  ggplot2::theme(plot.title=ggplot2::element_text(face='bold'),
    panel.grid.minor=ggplot2::element_blank(),legend.position='bottom')
exportar(f09,'09_migrant_stocks_share_by_income',width=12,height=6.3)

# 5. ESCENARIOS WPP (SLIDE 5: DOS FIGURAS) ----------------------------------
# Leer solo columnas necesarias del archivo grande OtherVariants.
other <- readr::read_csv(other_path,show_col_types=FALSE,progress=FALSE,
  col_select=c('ISO3_code','Variant','Time','TPopulation1July')) |>
  dplyr::filter(Variant=='Zero migration',!is.na(ISO3_code),ISO3_code!='',
                 Time>=2024,Time<=2100) |>
  dplyr::transmute(ISO3_code,Time=as.integer(Time),
    Population_zero_thousands=TPopulation1July)
if(anyDuplicated(other[c('ISO3_code','Time')])) stop('Duplicated Zero migration records.')
scenarios <- wpp |>
  dplyr::filter(Time>=2024,Time<=2100) |>
  dplyr::inner_join(other,by=c('ISO3_code','Time')) |>
  dplyr::filter(!is.na(TPopulation1July),!is.na(Population_zero_thousands)) |>
  dplyr::mutate(
    Gap_millions=(TPopulation1July-Population_zero_thousands)/1000,
    Gap_percent=100*(TPopulation1July-Population_zero_thousands)/Population_zero_thousands)
save_table(scenarios |>
  dplyr::transmute(ISO3_code,Country=Location,Income=income,Time,
    Medium_population_thousands=TPopulation1July,
    Zero_population_thousands=Population_zero_thousands,
    Gap_millions,Gap_percent),
  'A07_country_scenario_comparison_2024_2100')

income_scenarios <- scenarios |>
  dplyr::filter(!is.na(income)) |>
  dplyr::group_by(income,Time) |>
  dplyr::summarise(Medium_millions=sum(TPopulation1July)/1000,
    Zero_migration_millions=sum(Population_zero_thousands)/1000,
    n_countries=dplyr::n_distinct(ISO3_code),.groups='drop') |>
  dplyr::mutate(Gap_millions=Medium_millions-Zero_migration_millions)
save_table(income_scenarios,'F13_income_projection_scenarios_2024_2100')
save_table(dplyr::filter(income_scenarios,Time==2050),
           'A08_scenario_gap_income_2050')
income_scenarios_long <- income_scenarios |>
  tidyr::pivot_longer(c(Medium_millions,Zero_migration_millions),
    names_to='scenario',values_to='millions') |>
  dplyr::mutate(scenario=factor(dplyr::recode(scenario,
    Medium_millions='Medium',Zero_migration_millions='Zero migration'),
    levels=c('Medium','Zero migration')))
f13 <- ggplot2::ggplot(income_scenarios_long,
  ggplot2::aes(Time,millions,color=scenario)) +
  ggplot2::geom_line(linewidth=1.1)+
  ggplot2::facet_wrap(~income,scales='free_y',nrow=1)+
  ggplot2::scale_color_manual(values=c('Medium'='#F87870','Zero migration'='#04B8C1'))+
  ggplot2::labs(title='Projected population with vs. without migration by income',
    subtitle='Official WPP variants; income groups fixed at WB 2026',
    x='Year',y='Millions of residents',color='Scenario')+
  ggplot2::theme_minimal(base_size=12)+
  ggplot2::theme(plot.title=ggplot2::element_text(face='bold'),
    panel.grid.minor=ggplot2::element_blank(),legend.position='bottom')
exportar(f13,'13_population_with_without_migration_by_income',width=12,height=7)

rank_gap <- scenarios |>
  dplyr::filter(Time==2050) |>
  dplyr::slice_max(Gap_millions,n=15,with_ties=FALSE) |>
  dplyr::mutate(Country=forcats::fct_reorder(Location,Gap_millions))
save_table(rank_gap |>
  dplyr::transmute(ISO3_code,Country=as.character(Country),Income=income,
    Gap_millions,Gap_percent,Medium_thousands=TPopulation1July,
    Zero_thousands=Population_zero_thousands),
  'F12_top_15_population_scenario_gap_2050')
f12 <- ggplot2::ggplot(rank_gap,
  ggplot2::aes(Gap_millions,Country,fill=income))+
  ggplot2::geom_col()+
  ggplot2::scale_fill_manual(values=c('Low income'='#F87870',
    'Middle income'='#00B94E','High income'='#6198F9'))+
  ggplot2::labs(title='Projected population difference with migration (2050)',
    subtitle='WPP Medium minus Zero migration; difference in millions',
    x='Millions of people',y=NULL,fill='Income group')+
  ggplot2::theme_minimal(base_size=12)+
  ggplot2::theme(plot.title=ggplot2::element_text(face='bold'),
    panel.grid.minor=ggplot2::element_blank(),legend.position='bottom')
exportar(f12,'12_projected_population_gap_2050',width=10,height=7)

# 6. RESUMEN AUTOMATICO PARA INSERTAR EN RESULTS ------------------------------
report_file <- file.path(ruta_salida,'RESULTS_summary_for_article.txt')
base_2023 <- dplyr::filter(coverage,Time==2023)
gaps_2050 <- dplyr::filter(income_scenarios,Time==2050)
country_germany <- dplyr::filter(examples,ISO3_code=='DEU')
country_spain <- dplyr::filter(examples,ISO3_code=='ESP')
lines <- c(
  'DATAQUEST 2026 | RESULTS — WPP 2024 and International Migrant Stock 2024',
  'Method: Country/Area rows with valid ISO3; 2023 estimates and 2024+ WPP projections.',
  '',
  sprintf('2023: %d countries or areas; %d natural decline; %d full offset; %d partial offset.',
    base_2023$country_areas,base_2023$natural_decline,
    base_2023$full_offset,base_2023$partial_offset),
  sprintf('Countries/areas with WB income group in 2023: %d.',base_2023$with_income),
  sprintf('2023: Germany MCI %.3f; Spain MCI %.3f.',country_germany$MCI,country_spain$MCI),
  '',
  '2050 WPP Medium minus Zero migration by fixed WB income group (millions):',
  paste(sprintf('%s: %+.2f',as.character(gaps_2050$income),gaps_2050$Gap_millions),collapse=' | '),
  '',
  'WARNING: Migration stocks (persons) are not annual net migration flows.',
  'WARNING: Weighted national fertility rates are not official continental TFRs.',
  'WARNING: The 2050 gap compares projection scenarios; it is not a causal estimate.',
  'WARNING: Machine-learning metrics belong to the separate Python experiment.',
  'SENSITIVITY: See A04_MCI_sensitivity_by_decline_threshold.csv.',
  'COUNTRY COVERAGE: See A01_sample_and_compensation_counts.csv.',
  'DEFINITIONS: MCI = NetMigrations / abs(NatChange) when N<0 and M>0.',
  'CITED SOURCES: UN DESA WPP 2024; International Migrant Stock 2024; World Bank FY2027 income groups.'
)
writeLines(lines,report_file,useBytes=TRUE)
cat(paste(lines,collapse='\n'),'\n')
message('FINISHED. Seven presentation figures (PNG + PDF) at: ',ruta_fig)
message('Article tables and sensitivity checks at: ',ruta_tab)
message('Narrative numerical summary: ',report_file)

