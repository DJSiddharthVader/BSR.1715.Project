MAX_CODES_INCLUSION_THRESHOLD <- Inf # exclude any patients wit > .x codes assigned
PATIENT_DEMOGRAPHICS <- 
    c(
        'gender', 
        'current_age', 
        'is_deceased', 
        'is_religious', 
        'is_married', 
        'is_relationship', 
        'is_cisgender', 
        'ethnicity'
    )
PATIENT_HISTORY_SHAPE_FEATURES <- 
    c(
        'n_codes.feature', 
        'history_length', 
        'n_visits', 
        'mean_codes_per_visit', 
        'code_frequency', 
        'normalized_mean_time', 
        'KS_vs_uniform', 
        'shannon_entropy', 
        'burstiness'
    )
# Religiosity 
## make list of religions
# Ones im like erm . do we include bc cultural vs actural organized religion? 
# NATIVE AMERICAN TRADITIONS, WICCA, HUMANIST, 
RELIGIONS_LABELS <- 
    c( 
        "AFRICAN DIASPORA TRADITIONS",
        "BAHÁ'Í",
        "BAPTIST",
        "BUDDHIST",
        "CATHOLIC",
        "CHRISTIAN",
        "EVANGELICAL",
        "HINDU",
        "JAIN",
        "JEHOVAH WITNESS",
        "JEWISH",
        "LATTER-DAY SAINTS/MORMON",
        "MUSLIM",
        "NATIVE AMERICAN TRADITIONS",
        "ORTHODOX CHRISTIAN",
        "PAGAN/WICCAN",
        "PENTECOSTAL",
        "PROTESTANT",
        "SEVENTH DAY ADVENTIST",
        "SHINTO",
        "SIKH"
    )
NON_RELIGIOUS_LABELS <- 
    c(
        "UNAFFILIATED/NONE",
        "NONE",
        "ATHEIST",
        "HUMANIST",
        "SPIRITUAL",
        "NOT RELIGIOUS"
    )
UNKNOWN_LABELS <- 
    c(
        "UNKNOWN/OTHER",
        "UNKNOWN/UNABLE TO OBTAIN",
        "PATIENT DECLINED",
        "OTHER",
        "Unknown",
        "Other",
        "PT Declined"
    )
# Marital Status
# lists of marital statuses
# here we could shift because we have like divorced, widowed to add a
# component of change but like we dk when that happened saur 
#sticking to either unknown, married, relationship, or single for everyone else
MARRIED_LABELS <- c("MARRIED/CIVIL UNION")
SIGNIFICANT_OTHER_LABELS <- 
    c(
        "MARRIED/CIVIL UNION",
        "SIGNIFICANT OTHER/LIFE PARTNER"
    )
