*==============================================================================
*                                   S Y P A
*        Desigualdad de aprendizaje en Argentina - Pruebas Aprender
*
*  ORDEN DE EJECUCIÓN (importante: no alterar)
*    PARTE 0 - Setup y programa auxiliar de provincias
*    PARTE 1 - Limpieza PRIMARIA    (2016, 2018, 2021, 2023)
*    PARTE 2 - Limpieza SECUNDARIA  (2016, 2017, 2019, 2022, 2024)
*    PARTE 3 - Preparación del Relevamiento Anual (RA)
*    PARTE 4 - Merge subvención -> bases "_clean_ra" con 3 categorías de gestión
*    PARTE 5 - Loops de resultados (nivel, dispersión, brechas, Gini)
*    PARTE 6 - Exports para gráficos (2x2 welfare + ranking provincial)
*    PARTE 7 - Variance decomposition
*
*  REGLA DE ORO DEL PIPELINE:
*    Base_X_clean     = fuente limpia, SIN subvención. Nunca se pisa.
*    Base_X_clean_ra  = salida CON subvención. Se regenera de cero cada corrida.
*    Los merges SIEMPRE leen de _clean y escriben en _clean_ra.
*
*  SOBRE LOS IDs DE ESCUELA (el problema que costó resolver):
*    - Aprender 2016-2023: ID anonimizado (14 dígitos).
*      Cruza con los RA "viejos" (los provistos junto a las bases usuarias).
*    - Aprender 2024: CUE real (15 dígitos).
*      Cruza con el RA 2024 descargado del portal abierto.
*    -> La carpeta RA debe tener: RA viejos 2016-2023 + RA nuevo 2024.
*==============================================================================


*==============================================================================
* PARTE 0 - SETUP
*==============================================================================

clear all
set more off

* Set ROOT to the folder that holds Primaria/, Secundaria/ and RA/
global ROOT "."
global PRIM "${ROOT}/Primaria"
global SEC  "${ROOT}/Secundaria"
global RA   "${ROOT}/RA"

* Paquetes (correr una vez; después se pueden comentar)
* ssc install ineqdeco, replace

*------------------------------------------------------------------------------
* Programa auxiliar: nombres de provincia a partir del código de jurisdicción.
* Se define una vez y se llama en las 9 bases. Incluye un control: si algún
* código no matchea, avisa (bug silencioso clásico).
* Requiere que exista la variable numérica "ïjurisdiccion".
*------------------------------------------------------------------------------
capture program drop provincias
program define provincias
    capture drop provincia
    gen provincia = "0"
    replace provincia="CABA"                if ïjurisdiccion==2
    replace provincia="Buenos Aires"        if ïjurisdiccion==6
    replace provincia="Catamarca"           if ïjurisdiccion==10
    replace provincia="Córdoba"             if ïjurisdiccion==14
    replace provincia="Corrientes"          if ïjurisdiccion==18
    replace provincia="Chaco"               if ïjurisdiccion==22
    replace provincia="Chubut"              if ïjurisdiccion==26
    replace provincia="Entre Ríos"          if ïjurisdiccion==30
    replace provincia="Formosa"             if ïjurisdiccion==34
    replace provincia="Jujuy"               if ïjurisdiccion==38
    replace provincia="La Pampa"            if ïjurisdiccion==42
    replace provincia="La Rioja"            if ïjurisdiccion==46
    replace provincia="Mendoza"             if ïjurisdiccion==50
    replace provincia="Misiones"            if ïjurisdiccion==54
    replace provincia="Neuquén"             if ïjurisdiccion==58
    replace provincia="Río Negro"           if ïjurisdiccion==62
    replace provincia="Salta"               if ïjurisdiccion==66
    replace provincia="San Juan"            if ïjurisdiccion==70
    replace provincia="San Luis"            if ïjurisdiccion==74
    replace provincia="Santa Cruz"          if ïjurisdiccion==78
    replace provincia="Santa Fe"            if ïjurisdiccion==82
    replace provincia="Santiago del Estero" if ïjurisdiccion==86
    replace provincia="Tucumán"             if ïjurisdiccion==90
    replace provincia="Tierra del Fuego"    if ïjurisdiccion==94

    count if provincia=="0"
    if r(N)>0 di as error "  OJO: " r(N) " obs sin provincia asignada"
end


*==============================================================================
* PARTE 1 - LIMPIEZA PRIMARIA
*
* Todas las bases quedan con el mismo esquema:
*   id1 id2 provincia sector nse_puntaje cuartil_nse_nac cuartil_nse_prov
*   lpuntaje mpuntaje lpondera mpondera ldesemp mdesemp
*   below_len below_mat año nivel
*==============================================================================

cd "$PRIM"

*------------------------------- 2016 -----------------------------------------
use Base_primaria_2016, clear

format id1 %20.0g
egen id2 = group(id1)

destring isocioa_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace

rename cod_provincia ïjurisdiccion
provincias

rename isocioa_puntaje nse_puntaje

* Cuartil NACIONAL: el que se usa para las brechas Q4-Q1 (el índice de NSE de
* Aprender ya es una escala nacional común). El provincial queda solo para
* análisis dentro de cada provincia.
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)

* Cobertura del NSE (cambia mucho entre olas -> caveat para las brechas)
gen miss_nse = missing(nse_puntaje)
di _n "==== PRIMARIA 2016: % sin NSE ===="
sum miss_nse

* Bajo mínimo = niveles 1 y 2 (Por debajo del básico + Básico).
* Validado al decimal contra los informes oficiales de Aprender 2016 y 2018.
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)

gen año   = 2016
gen nivel = "primaria"

save Base_primaria_2016_clean, replace

*------------------------------- 2018 -----------------------------------------
use Base_primaria_2018, clear
format id1 %20.0g
egen id2 = group(id1)
destring isocioa_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
rename cod_provincia ïjurisdiccion
provincias
rename isocioa_puntaje nse_puntaje
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== PRIMARIA 2018: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2018
gen nivel = "primaria"
save Base_primaria_2018_clean, replace

*------------------------------- 2021 -----------------------------------------
* Desde 2021 cambian los nombres: nse_puntaje (ya viene así) y jurisdiccion
use Base_primaria_2021, clear
format id1 %20.0g
egen id2 = group(id1)
destring nse_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
rename jurisdiccion ïjurisdiccion
provincias
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== PRIMARIA 2021: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2021
gen nivel = "primaria"
save Base_primaria_2021_clean, replace

*------------------------------- 2023 -----------------------------------------
use Base_primaria_2023, clear
format id1 %20.0g
egen id2 = group(id1)
destring nse_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
rename jurisdiccion ïjurisdiccion
provincias
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== PRIMARIA 2023: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2023
gen nivel = "primaria"
save Base_primaria_2023_clean, replace


*==============================================================================
* PARTE 2 - LIMPIEZA SECUNDARIA
*==============================================================================

cd "$SEC"

*------------------------------- 2016 -----------------------------------------
use Base_secundaria_2016, clear
format id1 %20.0g
egen id2 = group(id1)
destring isocioa_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
rename cod_provincia ïjurisdiccion
provincias
rename isocioa_puntaje nse_puntaje
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== SECUNDARIA 2016: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2016
gen nivel = "secundaria"
save Base_secundaria_2016_clean, replace

*------------------------------- 2017 -----------------------------------------
use Base_secundaria_2017, clear
format id1 %20.0g
egen id2 = group(id1)
destring isocioa_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
rename cod_provincia ïjurisdiccion
provincias
rename isocioa_puntaje nse_puntaje
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== SECUNDARIA 2017: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2017
gen nivel = "secundaria"
save Base_secundaria_2017_clean, replace

*------------------------------- 2019 -----------------------------------------
* OJO: en 2019 los puntajes se llaman "tel" (lengua) y "tem" (matemática)
use Base_secundaria_2019, clear
format id1 %20.0g
egen id2 = group(id1)
destring isocioa_puntaje lpondera mpondera tel tem mdesemp ldesemp ponder, dpcomma replace
rename tel lpuntaje
rename tem mpuntaje
rename cod_provincia ïjurisdiccion
provincias
rename isocioa_puntaje nse_puntaje
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== SECUNDARIA 2019: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2019
gen nivel = "secundaria"
save Base_secundaria_2019_clean, replace

*------------------------------- 2022 -----------------------------------------
use Base_secundaria_2022, clear
format id1 %20.0g
egen id2 = group(id1)
destring nse_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
rename jurisdiccion ïjurisdiccion
provincias
egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== SECUNDARIA 2022: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2022
gen nivel = "secundaria"
save Base_secundaria_2022_clean, replace

*------------------------------- 2024 -----------------------------------------
* OJO 2024: cambia todo el esquema de nombres (ID, NSE_puntaje, ponderL/M)
* y el ID de escuela pasa a ser el CUE real (15 díg.), no el anonimizado.
use Base_secundaria_2024, clear

rename ID          id1          // <-- CLAVE: sin esto el merge no encuentra id1
rename NSE_puntaje nse_puntaje
rename ponderL     lpondera
rename ponderM     mpondera

format id1 %20.0g
egen id2 = group(id1)

destring nse_puntaje lpondera mpondera lpuntaje mpuntaje mdesemp ldesemp ponder, dpcomma replace
capture destring juris, replace

rename jurisdiccion ïjurisdiccion
provincias

egen cuartil_nse_prov = xtile(nse_puntaje) if !missing(nse_puntaje), n(4) by(provincia)
egen cuartil_nse_nac  = xtile(nse_puntaje) if !missing(nse_puntaje), n(4)
gen miss_nse = missing(nse_puntaje)
di _n "==== SECUNDARIA 2024: % sin NSE ===="
sum miss_nse
gen below_len = (ldesemp<=2) if !missing(ldesemp)
gen below_mat = (mdesemp<=2) if !missing(mdesemp)
gen año   = 2024
gen nivel = "secundaria"
save Base_secundaria_2024_clean, replace


*==============================================================================
* PARTE 3 - PREPARACIÓN DEL RELEVAMIENTO ANUAL (RA)
*
* De cada RA me quedo SOLO con id1 + subvención primaria + subvención secundaria.
* Quedarse con pocas variables evita colisiones en el merge: el RA también trae
* "provincia", "sector" y "ambito", que ya existen en las bases de Aprender.
*
* Truco del "unab *estatalprimariasi": los RA de 2020 y 2023 vienen con el
* encoding roto ("SubvenciÃ³n"), así que no se puede escribir el nombre completo.
* El sufijo es ASCII puro y matchea en las dos versiones.
*==============================================================================

cd "$RA"

foreach a in 2016 2017 2018 2019 2021 2022 2023 2024 {

    import delimited using "RA`a'.csv", delimiter(";") varnames(1) clear

    * el ID es siempre la primera columna (evita el problema del BOM)
    ds
    local idvar : word 1 of `r(varlist)'
    rename `idvar' id1

    unab vprim : *estatalprimariasi
    rename `vprim' subv_prim
    unab vsec  : *estatalsecundariasi
    rename `vsec' subv_sec

    capture unab vamb : *ambito*
    capture rename `vamb' amb_ra
    capture confirm variable amb_ra
    if _rc  gen amb_ra = ""

    keep id1 subv_prim subv_sec amb_ra
    duplicates drop id1, force
    tab amb_ra, m                     // <-- MIRÁ esto la 1ª vez: texto o número?

    di _n "==== RA `a' ===="
    count
    tab subv_prim, m                  // los valores son "X" o vacío
    tab subv_sec, m

    save "RA`a'_clean", replace
}


*==============================================================================
* PARTE 4 - MERGE SUBVENCIÓN -> tres categorías de gestión
*
* sector3:  1 = Estatal
*           2 = Privada subvencionada   (privada CON subsidio estatal)
*           3 = Privada sin subvención
*
* Uso la subvención DEL NIVEL correspondiente: una escuela puede tener el
* jardín subvencionado y la primaria no.
*
* merge m:1  -> muchos alumnos (Aprender) contra una escuela (RA).
* SIEMPRE mirar el "tab _m_ra": un merge que no matchea NO da error, da vacío.
*==============================================================================

*--------------------------------- PRIMARIA -----------------------------------
cd "$PRIM"

foreach a in 2016 2018 2021 2023 {

    use "Base_primaria_`a'_clean", clear      // <-- fuente SIN subvención

    * los capture drop van de a uno: si se ponen todos juntos y una variable
    * no existe, el drop entero falla y no borra nada
    capture drop _m_ra
    capture drop subv_prim
    capture drop subvencionada
    capture drop sector3

    merge m:1 id1 using "$RA/RA`a'_clean", ///
        keep(master match) keepusing(subv_prim amb_ra) gen(_m_ra)

    di _n "==== PRIMARIA `a': tasa de merge (debe ser ~100%) ===="
    tab _m_ra

    gen subvencionada = (subv_prim=="X") if _m_ra==3

    gen sector3 = .
    replace sector3 = 1 if sector==1
    replace sector3 = 2 if sector==2 & subvencionada==1
    replace sector3 = 3 if sector==2 & subvencionada==0
    label define s3 1 "Estatal" 2 "Privada subvencionada" 3 "Privada sin subvención", replace
    label values sector3 s3

	capture drop rural
    gen byte rural = .
    replace rural = 1 if inlist(lower(strtrim(amb_ra)), "rural")
    replace rural = 0 if inlist(lower(strtrim(amb_ra)), "urbano","urbana")

    di _n "==== PRIMARIA `a': composición de la matrícula ===="
    tab sector3, m
    tab sector3 [aw=ponder]           // % de MATRÍCULA por tipo de gestión

    save "Base_primaria_`a'_clean_ra", replace   // <-- salida CON subvención
}

*-------------------------------- SECUNDARIA ----------------------------------
cd "$SEC"

foreach a in 2016 2017 2019 2022 2024 {

    use "Base_secundaria_`a'_clean", clear

    capture drop _m_ra
    capture drop subv_sec
    capture drop subvencionada
    capture drop sector3

    merge m:1 id1 using "$RA/RA`a'_clean", ///
        keep(master match) keepusing(subv_sec amb_ra) gen(_m_ra)

    di _n "==== SECUNDARIA `a': tasa de merge ===="
    tab _m_ra

    gen subvencionada = (subv_sec=="X") if _m_ra==3

    gen sector3 = .
    replace sector3 = 1 if sector==1
    replace sector3 = 2 if sector==2 & subvencionada==1
    replace sector3 = 3 if sector==2 & subvencionada==0
    label define s3 1 "Estatal" 2 "Privada subvencionada" 3 "Privada sin subvención", replace
    label values sector3 s3
	
	capture drop rural
    gen byte rural = .
    replace rural = 1 if inlist(lower(strtrim(amb_ra)), "rural")
    replace rural = 0 if inlist(lower(strtrim(amb_ra)), "urbano","urbana")

    di _n "==== SECUNDARIA `a': composición de la matrícula ===="
    tab sector3, m
    tab sector3 [aw=ponder]

    save "Base_secundaria_`a'_clean_ra", replace
}

*--------- Check: ¿la condición de subvención es estable en el tiempo? ---------
* Sirve para saber si se puede imputar un año faltante desde otro.
use "$RA/RA2016_clean", clear
keep id1 subv_sec
rename subv_sec subv_2016
tempfile r16
save `r16'

use "$RA/RA2022_clean", clear
keep id1 subv_sec
rename subv_sec subv_2022
merge 1:1 id1 using `r16', keep(match) nogen

gen sub16 = (subv_2016=="X")
gen sub22 = (subv_2022=="X")
di _n "==== Estabilidad de la subvención, 2016 vs 2022 ===="
di "La diagonal alta = la condición casi no cambia."
tab sub16 sub22, row


*==============================================================================
* PARTE 5 - LOOPS DE RESULTADOS
*
* Una fila por año x materia:
*   NIVEL      : media, % bajo mínimo
*   DISPERSIÓN : sd, p10, p90, p90-p10, Gini relativo y absoluto
*   BRECHAS    : NSE (Q4-Q1), gestión (3 categorías), territorial (máx-mín prov)
*
* Notas:
*  - Cada materia tiene SU ponderador (lpondera / mpondera). No cruzarlos.
*  - Gini relativo  = el de los informes internacionales (divide por la media).
*    Gini absoluto  = Gini x media; es el comparable entre años cuando la media
*                     cae, que es justo lo que pasa acá.
*  - La brecha Q4-Q1 NO es comparable limpia entre olas: la cobertura del NSE
*    pasa de ~80% (2016) a ~100% (2023). Por eso se guarda N_nse.
*==============================================================================

*--------------------------------- PRIMARIA -----------------------------------
cd "$PRIM"

tempname res
postfile `res' int año str4 materia long N long N_nse ///
    double media sd p10 p90 p90_10 pct_below brecha_q4q1 ///
    m_estatal m_subv m_privpura ///
    brecha_subv_est brecha_privpura_est brecha_privpura_subv ///
    brecha_maxmin_prov gini_rel gini_abs ///
    using "resultados_primaria.dta", replace

foreach a in 2016 2018 2021 2023 {

    use "Base_primaria_`a'_clean_ra", clear

    foreach m in len mat {

        if "`m'"=="len" {
            local score lpuntaje
            local w     lpondera
            local below below_len
        }
        else {
            local score mpuntaje
            local w     mpondera
            local below below_mat
        }

        *--- nivel y dispersión ---
        sum `score' [aw=`w'] if !missing(`score') & `w'>0
        local N   = r(N)
        local mu  = r(mean)
        local sd_ = r(sd)

        _pctile `score' [aw=`w'] if !missing(`score') & `w'>0, p(10 90)
        local p10_  = r(r1)
        local p90_  = r(r2)
        local p9010 = `p90_' - `p10_'

        ineqdeco `score' [aw=`w'] if !missing(`score') & `w'>0
        local gini_rel = r(gini)
        local gini_abs = r(gini)*`mu'

        sum `below' [aw=`w']
        local pbelow = r(mean)*100

        *--- brecha socioeconómica (cuartil nacional) ---
        count if !missing(cuartil_nse_nac) & !missing(`score')
        local nnse = r(N)
        sum `score' [aw=`w'] if cuartil_nse_nac==1
        local q1 = r(mean)
        sum `score' [aw=`w'] if cuartil_nse_nac==4
        local q4 = r(mean)
        local bq = `q4' - `q1'

        *--- brechas por tipo de gestión (3 categorías) ---
        sum `score' [aw=`w'] if sector3==1
        local mest = r(mean)
        sum `score' [aw=`w'] if sector3==2
        local msub = r(mean)
        sum `score' [aw=`w'] if sector3==3
        local mpp  = r(mean)
        local b_sub_est = `msub' - `mest'
        local b_pp_est  = `mpp'  - `mest'
        local b_pp_sub  = `mpp'  - `msub'

        *--- brecha territorial ---
        preserve
        collapse (mean) mprov=`score' [aw=`w'] if !missing(`score'), by(provincia)
        sum mprov
        local bmm = r(max) - r(min)
        restore

        post `res' (`a') ("`m'") (`N') (`nnse') (`mu') (`sd_') (`p10_') (`p90_') ///
            (`p9010') (`pbelow') (`bq') ///
            (`mest') (`msub') (`mpp') ///
            (`b_sub_est') (`b_pp_est') (`b_pp_sub') ///
            (`bmm') (`gini_rel') (`gini_abs')
    }
}
postclose `res'

use "resultados_primaria.dta", clear
format media sd p10 p90 p90_10 pct_below brecha_* m_* %6.1f
format gini_rel gini_abs %6.3f
di _n "==== PRIMARIA: nivel y dispersión ===="
list año materia media pct_below p90_10 gini_abs, sep(0) noobs
di _n "==== PRIMARIA: medias por tipo de gestión ===="
list año materia m_estatal m_subv m_privpura, sep(0) noobs
export excel using "resultados_primaria.xlsx", firstrow(variables) replace

*-------------------------------- SECUNDARIA ----------------------------------
cd "$SEC"

tempname res2
postfile `res2' int año str4 materia long N long N_nse ///
    double media sd p10 p90 p90_10 pct_below brecha_q4q1 ///
    m_estatal m_subv m_privpura ///
    brecha_subv_est brecha_privpura_est brecha_privpura_subv ///
    brecha_maxmin_prov gini_rel gini_abs ///
    using "resultados_secundaria.dta", replace

foreach a in 2016 2017 2019 2022 2024 {

    use "Base_secundaria_`a'_clean_ra", clear

    foreach m in len mat {

        if "`m'"=="len" {
            local score lpuntaje
            local w     lpondera
            local below below_len
        }
        else {
            local score mpuntaje
            local w     mpondera
            local below below_mat
        }

        sum `score' [aw=`w'] if !missing(`score') & !missing(`w') & `w'>0
        local N   = r(N)
        local mu  = r(mean)
        local sd_ = r(sd)

        _pctile `score' [aw=`w'] if !missing(`score') & !missing(`w') & `w'>0, p(10 90)
        local p10_  = r(r1)
        local p90_  = r(r2)
        local p9010 = `p90_' - `p10_'

        ineqdeco `score' [aw=`w'] if !missing(`score') & !missing(`w') & `w'>0
        local gini_rel = r(gini)
        local gini_abs = r(gini)*`mu'

        sum `below' [aw=`w'] if !missing(`below')
        local pbelow = r(mean)*100

        count if !missing(cuartil_nse_nac) & !missing(`score')
        local nnse = r(N)
        sum `score' [aw=`w'] if cuartil_nse_nac==1
        local q1 = r(mean)
        sum `score' [aw=`w'] if cuartil_nse_nac==4
        local q4 = r(mean)
        local bq = `q4' - `q1'

        sum `score' [aw=`w'] if sector3==1
        local mest = r(mean)
        sum `score' [aw=`w'] if sector3==2
        local msub = r(mean)
        sum `score' [aw=`w'] if sector3==3
        local mpp  = r(mean)
        local b_sub_est = `msub' - `mest'
        local b_pp_est  = `mpp'  - `mest'
        local b_pp_sub  = `mpp'  - `msub'

        preserve
        collapse (mean) mprov=`score' [aw=`w'] if !missing(`score'), by(provincia)
        sum mprov
        local bmm = r(max) - r(min)
        restore

        post `res2' (`a') ("`m'") (`N') (`nnse') (`mu') (`sd_') (`p10_') (`p90_') ///
            (`p9010') (`pbelow') (`bq') ///
            (`mest') (`msub') (`mpp') ///
            (`b_sub_est') (`b_pp_est') (`b_pp_sub') ///
            (`bmm') (`gini_rel') (`gini_abs')
    }
}
postclose `res2'

use "resultados_secundaria.dta", clear
format media sd p10 p90 p90_10 pct_below brecha_* m_* %6.1f
format gini_rel gini_abs %6.3f
di _n "==== SECUNDARIA: nivel y dispersión ===="
list año materia media pct_below p90_10 gini_abs, sep(0) noobs
di _n "==== SECUNDARIA: medias por tipo de gestión ===="
list año materia m_estatal m_subv m_privpura, sep(0) noobs
export excel using "resultados_secundaria.xlsx", firstrow(variables) replace


*==============================================================================
* PARTE 6 - EXPORTS PARA GRÁFICOS
*
* 6a) 2x2 de welfare: X = cambio en dispersión (SD), Y = cambio en nivel (media).
*     Cuadrante abajo-izquierda = "nivelación para abajo".
* 6b) Ranking provincial: % bajo mínimo por provincia, primer año vs último.
*==============================================================================

*--------------------------- 2x2 NACIONAL - primaria --------------------------
cd "$PRIM"

use "resultados_primaria.dta", clear
keep año materia media sd
reshape wide media sd, i(materia) j(año)
gen d_nivel = media2023 - media2016     // positivo = mejora (sube la media)
gen d_disp  = sd2023   - sd2016         // positivo = más dispersión
list materia d_nivel d_disp, sep(0)
export excel materia d_nivel d_disp using "2x2_primaria.xlsx", ///
    firstrow(variables) sheet("nacional") replace

*-------------------------- 2x2 PROVINCIAL - primaria -------------------------
foreach m in mat len {

    if "`m'"=="mat" {
        local score mpuntaje
        local w     mpondera
        local hoja  "prov_math"
    }
    else {
        local score lpuntaje
        local w     lpondera
        local hoja  "prov_reading"
    }

    tempname p
    postfile `p' int año str30 provincia double media sd using "prov_`m'.dta", replace

    foreach a in 2016 2023 {
        use "Base_primaria_`a'_clean_ra", clear
        levelsof provincia, local(provs)
        foreach pr of local provs {
            sum `score' [aw=`w'] if provincia=="`pr'" & !missing(`score') & `w'>0
            post `p' (`a') ("`pr'") (r(mean)) (r(sd))
        }
    }
    postclose `p'

    use "prov_`m'.dta", clear
    reshape wide media sd, i(provincia) j(año)
    gen d_nivel = media2023 - media2016
    gen d_disp  = sd2023   - sd2016
    list provincia d_nivel d_disp, sep(0)
    export excel provincia d_nivel d_disp using "2x2_primaria.xlsx", ///
        firstrow(variables) sheet("`hoja'") sheetmodify
}

*-------------------------- RANKING provincial - primaria ---------------------
tempname rk
postfile `rk' int año str30 provincia double pb_mat pb_len using "ranking_prim.dta", replace

foreach a in 2016 2023 {
    use "Base_primaria_`a'_clean_ra", clear
    levelsof provincia, local(provs)
    foreach pr of local provs {
        sum below_mat [aw=mpondera] if provincia=="`pr'"
        local m = r(mean)*100
        sum below_len [aw=lpondera] if provincia=="`pr'"
        local l = r(mean)*100
        post `rk' (`a') ("`pr'") (`m') (`l')
    }
}
postclose `rk'

use "ranking_prim.dta", clear
reshape wide pb_mat pb_len, i(provincia) j(año)
gsort -pb_mat2023                        // de peor a mejor en mate 2023
list provincia pb_mat2016 pb_mat2023 pb_len2016 pb_len2023, sep(0)
export excel using "ranking_prim.xlsx", firstrow(variables) replace

*-------------------------- 2x2 NACIONAL - secundaria -------------------------
cd "$SEC"

use "resultados_secundaria.dta", clear
keep año materia media sd
keep if inlist(año, 2016, 2024)
reshape wide media sd, i(materia) j(año)
gen d_nivel = media2024 - media2016
gen d_disp  = sd2024   - sd2016
list materia d_nivel d_disp, sep(0)
export excel materia d_nivel d_disp using "2x2_secundaria.xlsx", ///
    firstrow(variables) sheet("nacional") replace

*------------------------- 2x2 PROVINCIAL - secundaria ------------------------
foreach m in mat len {

    if "`m'"=="mat" {
        local score mpuntaje
        local w     mpondera
        local hoja  "prov_math"
    }
    else {
        local score lpuntaje
        local w     lpondera
        local hoja  "prov_reading"
    }

    tempname p2
    postfile `p2' int año str30 provincia double media sd using "prov_sec_`m'.dta", replace

    foreach a in 2016 2024 {
        use "Base_secundaria_`a'_clean_ra", clear
        levelsof provincia, local(provs)
        foreach pr of local provs {
            sum `score' [aw=`w'] if provincia=="`pr'" & !missing(`score') & `w'>0
            post `p2' (`a') ("`pr'") (r(mean)) (r(sd))
        }
    }
    postclose `p2'

    use "prov_sec_`m'.dta", clear
    reshape wide media sd, i(provincia) j(año)
    gen d_nivel = media2024 - media2016
    gen d_disp  = sd2024   - sd2016
    list provincia d_nivel d_disp, sep(0)
    export excel provincia d_nivel d_disp using "2x2_secundaria.xlsx", ///
        firstrow(variables) sheet("`hoja'") sheetmodify
}

*------------------------- RANKING provincial - secundaria --------------------
tempname rk2
postfile `rk2' int año str30 provincia double pb_mat pb_len using "ranking_sec.dta", replace

foreach a in 2016 2024 {
    use "Base_secundaria_`a'_clean_ra", clear
    levelsof provincia, local(provs)
    foreach pr of local provs {
        sum below_mat [aw=mpondera] if provincia=="`pr'"
        local m = r(mean)*100
        sum below_len [aw=lpondera] if provincia=="`pr'"
        local l = r(mean)*100
        post `rk2' (`a') ("`pr'") (`m') (`l')
    }
}
postclose `rk2'

use "ranking_sec.dta", clear
reshape wide pb_mat pb_len, i(provincia) j(año)
gsort -pb_mat2024
list provincia pb_mat2016 pb_mat2024 pb_len2016 pb_len2024, sep(0)
export excel using "ranking_sec.xlsx", firstrow(variables) replace


*==============================================================================
* PARTE 7 - VARIANCE DECOMPOSITION
*
* Pregunta: ¿de dónde viene la variación en los aprendizajes?
*
* El R2 de cada regresión = fracción de la varianza TOTAL que explica esa
* dimensión. Lo que queda (1 - R2) es variación DENTRO de los grupos.
*
* OJO: los R2 individuales NO suman al conjunto, porque provincia, NSE y gestión
* están correlacionados (las provincias pobres tienen más NSE bajo y menos
* privadas). Para repartir el crédito de forma simétrica se usa Shapley.
*
* Columnas:
*   r2_prov    : solo provincia
*   r2_nse     : solo cuartil de NSE
*   r2_sector3 : solo tipo de gestión (3 categorías)
*   r2_3dim    : las tres juntas
*   r2_escuela : efectos fijos de escuela = share de varianza ENTRE escuelas
*   r2_esc_adj : el mismo, ajustado (con ~20k escuelas el crudo está inflado)
*   r2_resid   : 1 - r2_3dim = variación dentro de los grupos observables
*==============================================================================

*--------------------------------- PRIMARIA -----------------------------------
cd "$PRIM"

tempname vd
postfile `vd' int año str4 materia ///
    double r2_prov r2_nse r2_sector3 r2_3dim r2_escuela r2_esc_adj r2_resid ///
    using "vardecomp_primaria.dta", replace

foreach a in 2016 2018 2021 2023 {

    use "Base_primaria_`a'_clean_ra", clear
    capture drop prov_n
    egen prov_n = group(provincia)

    foreach m in len mat {
        if "`m'"=="len" {
            local score lpuntaje
            local w     lpondera
        }
        else {
            local score mpuntaje
            local w     mpondera
        }

        quietly reg `score' i.prov_n [aw=`w'] if !missing(`score')
        local rp = e(r2)

        quietly reg `score' i.cuartil_nse_nac [aw=`w'] if !missing(`score')
        local rn = e(r2)

        quietly reg `score' i.sector3 [aw=`w'] if !missing(`score')
        local rs = e(r2)

        quietly reg `score' i.prov_n i.cuartil_nse_nac i.sector3 [aw=`w'] if !missing(`score')
        local r3 = e(r2)
        local rr = 1 - e(r2)

        quietly areg `score' [aw=`w'] if !missing(`score'), absorb(id2)
        local re  = e(r2)
        local rea = e(r2_a)

        post `vd' (`a') ("`m'") (`rp') (`rn') (`rs') (`r3') (`re') (`rea') (`rr')
    }
}
postclose `vd'

use "vardecomp_primaria.dta", clear
format r2_* %6.3f
di _n "==== PRIMARIA: variance decomposition ===="
list, sep(0) noobs
export excel using "vardecomp_primaria.xlsx", firstrow(variables) replace

*-------------------------------- SECUNDARIA ----------------------------------
cd "$SEC"

tempname vd2
postfile `vd2' int año str4 materia ///
    double r2_prov r2_nse r2_sector3 r2_3dim r2_escuela r2_esc_adj r2_resid ///
    using "vardecomp_secundaria.dta", replace

foreach a in 2016 2017 2019 2022 2024 {

    use "Base_secundaria_`a'_clean_ra", clear
    capture drop prov_n
    egen prov_n = group(provincia)

    foreach m in len mat {
        if "`m'"=="len" {
            local score lpuntaje
            local w     lpondera
        }
        else {
            local score mpuntaje
            local w     mpondera
        }

        quietly reg `score' i.prov_n [aw=`w'] if !missing(`score')
        local rp = e(r2)

        quietly reg `score' i.cuartil_nse_nac [aw=`w'] if !missing(`score')
        local rn = e(r2)

        quietly reg `score' i.sector3 [aw=`w'] if !missing(`score')
        local rs = e(r2)

        quietly reg `score' i.prov_n i.cuartil_nse_nac i.sector3 [aw=`w'] if !missing(`score')
        local r3 = e(r2)
        local rr = 1 - e(r2)

        quietly areg `score' [aw=`w'] if !missing(`score'), absorb(id2)
        local re  = e(r2)
        local rea = e(r2_a)

        post `vd2' (`a') ("`m'") (`rp') (`rn') (`rs') (`r3') (`re') (`rea') (`rr')
    }
}
postclose `vd2'

use "vardecomp_secundaria.dta", clear
format r2_* %6.3f
di _n "==== SECUNDARIA: variance decomposition ===="
list, sep(0) noobs
export excel using "vardecomp_secundaria.xlsx", firstrow(variables) replace

*--------- Shapley: reparto del R2 entre provincia / NSE / gestión -------------
* Corre solo en el año más reciente (es lento).
* ssc install shapley2, replace

cd "$SEC"
use "Base_secundaria_2024_clean_ra", clear
capture drop prov_n
egen prov_n = group(provincia)
di _n "==== SHAPLEY - Secundaria 2024, matemática ===="
reg mpuntaje i.prov_n i.cuartil_nse_nac i.sector3 [aw=mpondera] if !missing(mpuntaje)
*shapley2, stat(r2)



*** ===== Tres sectores: medias por año=====

* --- PRIMARIA ---
cd "$PRIM"
use "resultados_primaria.dta", clear
keep año materia m_estatal m_subv m_privpura
format m_* %6.1f

di _n "==== PRIMARIA - LENGUA ===="
list año m_estatal m_subv m_privpura if materia=="len", sep(0) noobs

di _n "==== PRIMARIA - MATEMÁTICA ===="
list año m_estatal m_subv m_privpura if materia=="mat", sep(0) noobs

* --- SECUNDARIA ---
cd "$SEC"
use "resultados_secundaria.dta", clear
keep año materia m_estatal m_subv m_privpura
format m_* %6.1f

di _n "==== SECUNDARIA - LENGUA ===="
list año m_estatal m_subv m_privpura if materia=="len", sep(0) noobs

di _n "==== SECUNDARIA - MATEMÁTICA ===="
list año m_estatal m_subv m_privpura if materia=="mat", sep(0) noobs


***********+ PORCENTAJE POR DEBAJO DE NIVEL POR SECTOR
*--- PRIMARIA: % bajo mínimo por sector ---
cd "$PRIM"
foreach a in 2016 2018 2021 2023 {
    use "Base_primaria_`a'_clean_ra", clear
    di _n "==== `a' ===="
    di "LENGUA:"
    table sector3 [aw=lpondera], stat(mean below_len) nformat(%6.3f)
    di "MATE:"
    table sector3 [aw=mpondera], stat(mean below_mat) nformat(%6.3f)
}

*--- SECUNDARIA: % bajo mínimo por sector ---
cd "$SEC"
foreach a in 2016 2017 2019 2022 2024 {
    use "Base_secundaria_`a'_clean_ra", clear
    di _n "==== `a' ===="
    di "LENGUA:"
    table sector3 [aw=lpondera], stat(mean below_len) nformat(%6.3f)
    di "MATE:"
    table sector3 [aw=mpondera], stat(mean below_mat) nformat(%6.3f)
}


*==============================================================================
* PARTE 8 - EXPORT A NIVEL ESCUELA PARA POWERBI
*   1 fila por escuela x año x nivel. Stata calcula; PowerBI dibuja.
*==============================================================================
global OUT "${ROOT}/PowerBI"
capture mkdir "$OUT"

clear
tempfile master
save `master', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria"  cd "$PRIM"
    else                  cd "$SEC"
    foreach a in 2016 2017 2018 2019 2021 2022 2023 2024 {
        capture confirm file "Base_`n'_`a'_clean_ra.dta"
        if _rc continue        // saltea años que no existen en ese nivel
        use "Base_`n'_`a'_clean_ra", clear
        collapse ///
            (mean)  media_len=lpuntaje media_mat=mpuntaje media_nse=nse_puntaje ///
                    below_len below_mat ///
            (sd)    sd_len=lpuntaje sd_mat=mpuntaje ///
            (count) n_len=lpuntaje n_mat=mpuntaje ///
            (firstnm) provincia sector3 rural año nivel, by(id1)
        append using `master'
        save `master', replace
    }
}

use `master', clear

*--- sector de 4 categorías ---
gen byte sector4 = .
replace sector4 = 1 if sector3==1 & rural==1
replace sector4 = 2 if sector3==1 & rural==0
replace sector4 = 3 if sector3==2
replace sector4 = 4 if sector3==3
label define s4 1 "Estatal Rural" 2 "Estatal Urbano" ///
                3 "Privada subvencionada" 4 "Privada sin subvención", replace
label values sector4 s4
decode sector4, gen(sector4_txt)

*--- percentil de NSE por escuela DENTRO de año x nivel ---
* El NSE crudo NO es comparable entre años: la escala cambia fuerte
* (sd ~1 en 2016-2019, ~0.7 en 2022, ~5 en 2024). El percentil rankea
* dentro del año, así 2016 y 2024 quedan en el mismo eje 0-100.
gen nse_pct = .
levelsof año, local(yrs)
foreach y of local yrs {
    foreach nv in primaria secundaria {
        quietly count if año==`y' & nivel=="`nv'" & !missing(media_nse)
        if r(N) > 0 {
            xtile _tmp = media_nse if año==`y' & nivel=="`nv'" & !missing(media_nse), n(100)
            replace nse_pct = _tmp if año==`y' & nivel=="`nv'"
            drop _tmp
        }
    }
}

order id1 año nivel provincia sector3 sector4 sector4_txt rural ///
      n_len n_mat media_len media_mat sd_len sd_mat media_nse nse_pct ///
      below_len below_mat

di _n "==== base_escuela: filas por año x nivel ===="
tab año nivel
di _n "==== escuelas sin sector4 ===="
count if missing(sector4)
di _n "==== escuelas sin nse_pct ===="
count if missing(nse_pct)

export excel using "$OUT/base_escuela.xlsx", firstrow(variables) replace

*==============================================================================
* PARTE 9 - EXPORTS "TIDY" PARA POWERBI  (G1-G20, menos G11 = sexo, frizado)
*   Se pega AL FINAL del do-file, después de la PARTE 8.
*   Stata calcula la estadística, PowerBI dibuja.
*==============================================================================

global OUT "${ROOT}/PowerBI"
capture mkdir "$OUT"

global XMIN  100
global XMAX  750
global NGRID 120

capture program drop mk_sector4
program define mk_sector4
    capture drop sector4
    gen byte sector4 = .
    replace sector4 = 1 if sector3==1 & rural==1
    replace sector4 = 2 if sector3==1 & rural==0
    replace sector4 = 3 if sector3==2
    replace sector4 = 4 if sector3==3
    label define s4 1 "Estatal Rural" 2 "Estatal Urbano" ///
                    3 "Privada subvencionada" 4 "Privada sin subvención", replace
    label values sector4 s4
end


*==============================================================================
* 9.1  DENSIDADES por año - ALUMNO (G1)   -> densidades_alumno.xlsx
*   (Si preferís histograma nativo en PowerBI, NO copies 9.1, 9.2 ni 9.3)
*==============================================================================
tempfile dens
clear
save `dens', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2018 2021 2023
    }
    else {
        cd "$SEC"
        local years 2016 2017 2019 2022 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        foreach m in len mat {
            if "`m'"=="len" {
                local score lpuntaje
                local w     lpondera
            }
            else {
                local score mpuntaje
                local w     mpondera
            }
            preserve
            keep if !missing(`score') & `w'>0
            range grid $XMIN $XMAX $NGRID
            kdensity `score' [aw=`w'], at(grid) gen(dens) nograph
            rename grid x
            keep x dens
            keep if !missing(x)
            gen str10 nivel   = "`n'"
            gen str3  materia = "`m'"
            gen int   año     = `a'
            append using `dens'
            save `dens', replace
            restore
        }
    }
}
use `dens', clear
order nivel materia año x dens
export excel using "$OUT/densidades_alumno.xlsx", firstrow(variables) replace


*==============================================================================
* 9.2  DENSIDADES por año - ESCUELA (G2)   -> densidades_escuela.xlsx
*==============================================================================
tempfile densE
clear
save `densE', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2018 2021 2023
    }
    else {
        cd "$SEC"
        local years 2016 2017 2019 2022 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        collapse (mean) media_len=lpuntaje media_mat=mpuntaje, by(id1)
        foreach m in len mat {
            preserve
            keep if !missing(media_`m')
            range grid $XMIN $XMAX $NGRID
            kdensity media_`m', at(grid) gen(dens) nograph
            rename grid x
            keep x dens
            keep if !missing(x)
            gen str10 nivel   = "`n'"
            gen str3  materia = "`m'"
            gen int   año     = `a'
            append using `densE'
            save `densE', replace
            restore
        }
    }
}
use `densE', clear
order nivel materia año x dens
export excel using "$OUT/densidades_escuela.xlsx", firstrow(variables) replace

*==============================================================================
* 9.1b  UNIR densidades alumno + escuela para G1/G2 superpuestos
*   -> densidades_g1g2.xlsx  (columna 'unidad' = alumno / escuela)
*==============================================================================
import excel "$OUT/densidades_alumno.xlsx", firstrow clear
gen str8 unidad = "alumno"
tempfile a
save `a'

import excel "$OUT/densidades_escuela.xlsx", firstrow clear
gen str8 unidad = "escuela"
append using `a'

order unidad nivel materia año x dens
export excel using "$OUT/densidades_g1g2.xlsx", firstrow(variables) replace


*==============================================================================
* 9.3  DENSIDADES por SECTOR, puntas (primer vs último año)   (G1-bis, sector)
*   Solo dimensión sector (NSE se ve mejor en el scatter G5/G6).
*   Años: primer y último de cada nivel, para leer el movimiento.
*   -> densidades_sector.xlsx
*==============================================================================
tempfile densG
clear
save `densG', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2023
    }
    else {
        cd "$SEC"
        local years 2016 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        foreach m in len mat {
            if "`m'"=="len" {
                local score lpuntaje
                local w     lpondera
            }
            else {
                local score mpuntaje
                local w     mpondera
            }
            levelsof sector3, local(gs)
            foreach g of local gs {
                preserve
                keep if !missing(`score') & `w'>0 & sector3==`g'
                count
                if r(N) > 30 {
                    range grid $XMIN $XMAX $NGRID
                    kdensity `score' [aw=`w'], at(grid) gen(dens) nograph
                    rename grid x
                    keep x dens
                    keep if !missing(x)
                    gen str10 nivel   = "`n'"
                    gen str3  materia = "`m'"
                    gen int   año     = `a'
                    gen int   sector  = `g'
                    append using `densG'
                    save `densG', replace
                }
                restore
            }
        }
    }
}
use `densG', clear
label define s3 1 "Estatal" 2 "Privada subvencionada" 3 "Privada sin subvención", replace
label values sector s3
decode sector, gen(sector_txt)
order nivel materia año sector sector_txt x dens
export excel using "$OUT/densidades_sector.xlsx", firstrow(variables) replace


*==============================================================================
* 9.4  PERCENTILES por año (G3, G4)   -> percentiles.xlsx
*==============================================================================
tempname pc
postfile `pc' str10 nivel str3 materia int año ///
    double p10 p25 p50 p75 p90 p90_10 p75_25 ///
    using "$OUT/percentiles.dta", replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2018 2021 2023
    }
    else {
        cd "$SEC"
        local years 2016 2017 2019 2022 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        foreach m in len mat {
            if "`m'"=="len" {
                local score lpuntaje
                local w     lpondera
            }
            else {
                local score mpuntaje
                local w     mpondera
            }
            _pctile `score' [aw=`w'] if !missing(`score') & `w'>0, p(10 25 50 75 90)
            post `pc' ("`n'") ("`m'") (`a') ///
                (r(r1)) (r(r2)) (r(r3)) (r(r4)) (r(r5)) ///
                (r(r5)-r(r1)) (r(r4)-r(r2))
        }
    }
}
postclose `pc'
use "$OUT/percentiles.dta", clear
export excel using "$OUT/percentiles.xlsx", firstrow(variables) replace


*==============================================================================
* 9.5  BINSCATTER puntaje vs NSE (G5) + SLOPE (G7)
*   G5 (nube de un año): NSE CRUDO (nse_puntaje). Eje X interpretable dentro del año.
*   G7 (pendiente en el tiempo): NSE en z-score DENTRO del año -> "puntos por sd
*       de NSE", comparable entre olas pese a la re-estandarización.
*   -> binscatter_nse.xlsx  y  slopes_nse.xlsx
*==============================================================================
tempfile bs
clear
save `bs', emptyok replace

tempname sl
postfile `sl' str10 nivel str3 materia int año double slope se ///
    using "$OUT/slopes_nse.dta", replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2018 2021 2023
    }
    else {
        cd "$SEC"
        local years 2016 2017 2019 2022 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        keep if !missing(nse_puntaje)

        * percentil de NSE (para el eje del binscatter) y z-score dentro del año
        xtile nse_pct = nse_puntaje, n(100)
        quietly sum nse_puntaje
        gen nse_z = (nse_puntaje - r(mean)) / r(sd)

        foreach m in len mat {
            if "`m'"=="len" {
                local score lpuntaje
                local w     lpondera
            }
            else {
                local score mpuntaje
                local w     mpondera
            }
            * --- G7: slope sobre NSE estandarizado (comparable entre años) ---
            quietly reg `score' nse_z [aw=`w'] if !missing(`score') & `w'>0
            post `sl' ("`n'") ("`m'") (`a') (_b[nse_z]) (_se[nse_z])

            * --- G5: binscatter con NSE CRUDO (media de puntaje y de NSE por bin) ---
            preserve
            keep if !missing(`score') & `w'>0
            collapse (mean) score=`score' nse=nse_puntaje [aw=`w'], by(nse_pct)
            gen str10 nivel   = "`n'"
            gen str3  materia = "`m'"
            gen int   año     = `a'
            append using `bs'
            save `bs', replace
            restore
        }
    }
}
postclose `sl'

use `bs', clear
order nivel materia año nse_pct nse score
export excel using "$OUT/binscatter_nse.xlsx", firstrow(variables) replace

use "$OUT/slopes_nse.dta", clear
export excel using "$OUT/slopes_nse.xlsx", firstrow(variables) replace


*==============================================================================
* 9.6  BETWEEN/WITHIN (G8 NSE, G10 NSE x sector) + SD within (G9)
*   -> vardecomp_bw.xlsx  y  sd_within_cuartil.xlsx
*==============================================================================
tempname vd
postfile `vd' str10 nivel str3 materia int año str12 dim ///
    double var_total share_between share_within ///
    using "$OUT/vardecomp_bw.dta", replace

tempname sw
postfile `sw' str10 nivel str3 materia int año int cuartil double sd ///
    using "$OUT/sd_within_cuartil.dta", replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2018 2021 2023
    }
    else {
        cd "$SEC"
        local years 2016 2017 2019 2022 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        capture drop nse_sec
        egen nse_sec = group(cuartil_nse_nac sector3)

        foreach m in len mat {
            if "`m'"=="len" {
                local score lpuntaje
                local w     lpondera
            }
            else {
                local score mpuntaje
                local w     mpondera
            }
            quietly sum `score' [aw=`w'] if !missing(`score') & `w'>0
            local vtot = r(Var)

            quietly reg `score' i.cuartil_nse_nac [aw=`w'] if !missing(`score') & `w'>0
            post `vd' ("`n'") ("`m'") (`a') ("nse") (`vtot') (e(r2)) (1-e(r2))

            quietly reg `score' i.nse_sec [aw=`w'] if !missing(`score') & `w'>0
            post `vd' ("`n'") ("`m'") (`a') ("nse_sector") (`vtot') (e(r2)) (1-e(r2))

            forvalues q = 1/4 {
                quietly sum `score' [aw=`w'] if cuartil_nse_nac==`q' & !missing(`score') & `w'>0
                post `sw' ("`n'") ("`m'") (`a') (`q') (r(sd))
            }
        }
    }
}
postclose `vd'
postclose `sw'

use "$OUT/vardecomp_bw.dta", clear
export excel using "$OUT/vardecomp_bw.xlsx", firstrow(variables) replace
use "$OUT/sd_within_cuartil.dta", clear
export excel using "$OUT/sd_within_cuartil.xlsx", firstrow(variables) replace


*==============================================================================
* 9.7  CONTEOS sector x cuartil (G12 heatmap, G13 composición) -> conteos_celda.xlsx
*==============================================================================
tempfile ct
clear
save `ct', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local years 2016 2018 2021 2023
    }
    else {
        cd "$SEC"
        local years 2016 2017 2019 2022 2024
    }
    foreach a of local years {
        use "Base_`n'_`a'_clean_ra", clear
        keep if !missing(cuartil_nse_nac) & !missing(sector3)
        contract sector3 cuartil_nse_nac, freq(n)
        gen str10 nivel = "`n'"
        gen int   año   = `a'
        append using `ct'
        save `ct', replace
    }
}
use `ct', clear
order nivel año sector3 cuartil_nse_nac n
export excel using "$OUT/conteos_celda.xlsx", firstrow(variables) replace


*==============================================================================
* 9.8  ESCUELA x CUARTIL (G14, foco Q4)   -> escuela_cuartil.xlsx
*==============================================================================
tempfile ecu
clear
save `ecu', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local a 2023
    }
    else {
        cd "$SEC"
        local a 2024
    }
    use "Base_`n'_`a'_clean_ra", clear
    mk_sector4
    collapse (mean) media_len=lpuntaje media_mat=mpuntaje ///
             (count) n_len=lpuntaje n_mat=mpuntaje ///
             (firstnm) sector4, by(id1 cuartil_nse_nac)
    keep if !missing(cuartil_nse_nac)
    gen str10 nivel = "`n'"
    gen int   año   = `a'
    append using `ecu'
    save `ecu', replace
}
use `ecu', clear
order nivel año id1 cuartil_nse_nac sector4 n_len n_mat media_len media_mat
export excel using "$OUT/escuela_cuartil.xlsx", firstrow(variables) replace


*==============================================================================
* 9.9  TRAYECTORIAS DE ESCUELA (G18, G19, G20). Link SOLO 2016-2023.
*   primaria 2016->2023 ; secundaria 2016->2022 (2024 no cruza).
*   -> trayectorias_escuela.xlsx
*==============================================================================
tempfile tray
clear
save `tray', emptyok replace

foreach n in primaria secundaria {
    if "`n'"=="primaria" {
        cd "$PRIM"
        local first 2016
        local last  2023
    }
    else {
        cd "$SEC"
        local first 2016
        local last  2022
    }
    tempfile two
    clear
    save `two', emptyok replace
    foreach a in `first' `last' {
        use "Base_`n'_`a'_clean_ra", clear
        mk_sector4
        collapse (mean) media_len=lpuntaje media_mat=mpuntaje media_nse=nse_puntaje ///
                 (firstnm) sector4 provincia, by(id1)
        gen int año = `a'
        append using `two'
        save `two', replace
    }
    use `two', clear
    reshape wide media_len media_mat media_nse sector4, i(id1) j(año)

    keep if !missing(media_mat`first') & !missing(media_mat`last')

    gen cambio_mat = media_mat`last' - media_mat`first'
    gen cambio_len = media_len`last' - media_len`first'
    rename media_mat`first'  media_mat_ini
    rename media_mat`last'   media_mat_fin
    rename media_len`first'  media_len_ini
    rename media_len`last'   media_len_fin
    rename media_nse`first'  nse_ini
    rename sector4`first'    sector4
    gen str10 nivel = "`n'"

    keep id1 nivel sector4 provincia nse_ini ///
         media_mat_ini media_mat_fin cambio_mat ///
         media_len_ini media_len_fin cambio_len
    append using `tray'
    save `tray', replace
}
use `tray', clear
label define s4 1 "Estatal Rural" 2 "Estatal Urbano" ///
                3 "Privada subvencionada" 4 "Privada sin subvención", replace
label values sector4 s4
decode sector4, gen(sector4_txt)
order nivel id1 sector4 sector4_txt provincia nse_ini ///
      media_mat_ini media_mat_fin cambio_mat ///
      media_len_ini media_len_fin cambio_len
export excel using "$OUT/trayectorias_escuela.xlsx", firstrow(variables) replace


di _n "==== PARTE 9 COMPLETA: revisá $OUT ===="

