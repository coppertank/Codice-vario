# Funzione per pulire la descrizione civico degli utenti
pulisci_civico_utenti <- function(df) {
    df$descrizione_civico_ubicazione <- sapply(
        df$descrizione_civico_ubicazione,
        function(x) {
            # Se non c'è barra, ritorna il valore originale
            if (!grepl("/", x)) {
                return(x)
            }

            # Separazione prima/dopo la barra
            parti <- unlist(strsplit(x, "/", fixed = TRUE))
            prima_parte <- parti[1]
            dopo_barra <- parti[2]

            # Se dopo la barra ci sono solo numeri => restituisci solo la prima parte
            if (grepl("^\\d+$", dopo_barra)) {
                return(prima_parte)
            } else {
                # Caso barra con lettera => lascia invariato
                return(x)
            }
        }
    )

    return(df)
}


library(dplyr)
library(tidyr)

pulisci_civico_condomini <- function(df) {
    df %>%
        rowwise() %>%
        mutate(
            civico_expanded = list({
                x <- descrizione_civico_ubicazione

                # Se non c'è barra -> ritorna il civico come singolo valore
                if (!grepl("/", x)) {
                    return(x)
                }

                parti <- unlist(strsplit(x, "/", fixed = TRUE))
                prima <- parti[1]
                dopo <- parti[2]

                # Se dopo la barra c'è una lettera -> barrato, ritorna originale
                if (grepl("^[A-Za-z]+$", dopo)) {
                    return(x)
                }

                # Se dopo la barra c'è un numero: genera range
                if (grepl("^\\d+$", dopo)) {
                    start <- as.numeric(prima)
                    end <- as.numeric(dopo)

                    # Pari
                    if (start %% 2 == 0 & end %% 2 == 0) {
                        seq(start, end, by = 2) %>% as.character()

                        # Dispari
                    } else if (start %% 2 == 1 & end %% 2 == 1) {
                        seq(start, end, by = 2) %>% as.character()
                    } else {
                        # Caso misto (non frequente) → restituiamo solo il primo valore
                        prima
                    }
                } else {
                    x
                }
            })
        ) %>%
        unnest(civico_expanded) %>%
        rename(descrizione_civico_ubicazione_pulito = civico_expanded)
}


# Join utenti <-> condomini
utenti_condomini <- utenti %>%
    left_join(
        condomini_puliti,
        by = c(
            "codice_via_ubicazione" = "codice_via_ubicazione",
            "descrizione_civico_ubicazione" = "descrizione_civico_ubicazione_pulito"
        )
    )


utenti_condomini <- utenti_condomini %>%
    mutate(
        match = ifelse(
            is.na(descrizione_civico_ubicazione.y),
            "NO_MATCH",
            "MATCH"
        )
    )


# Numero di utenti matched / non matched
table(utenti_condomini$match)


utenti_senza_condominio <- utenti_condomini %>%
    filter(match == "NO_MATCH")

head(utenti_senza_condominio)


utenti_con_condominio <- utenti_condomini %>%
    filter(match == "MATCH")

head(utenti_con_condominio)
