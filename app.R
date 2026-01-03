# Meal Planner Shiny App (single-file)
#
# Run:
#   install.packages(c(
#     "shiny", "bslib", "dplyr", "tidyr", "readr", "stringr","openxlsx",
#     "lubridate", "ggplot2", "DT", "openxlsx", "jsonlite", "xml2"
#   ))
#   shiny::runApp()
#
# CSV Schemas (data/):
# 1) ingredients_nutrition.csv
#    ingredient_id, ingredient_name,
#    kcal_100g, protein_g_100g, fat_g_100g, carbs_g_100g, fiber_g_100g,
#    sodium_mg_100g, potassium_mg_100g, phosphorus_mg_100g, ...
# 2) recipes_long.csv (long format, 1 serving)
#    recipe_id, recipe_name, serving_size, ingredient_id, amount_g, instructions
# 3) disease_nutrition_rules.csv
#    disease_code, nutrient_key, rule_type, value, value2, note
#    rule_type in {set, multiply, add, min, max, range}
#    Apply order: set -> multiply/add -> range -> min/max
#
# If any file is missing, the app uses in-memory dummy data to stay runnable.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(ggplot2)
})

DATA_DIR <- file.path(getwd(), "data")

BASE_NUTRIENT_KEYS <- c(
  "carbs_g", "protein_g", "fat_g", "kcal",
  "potassium_mg", "phosphorus_mg", "sodium_mg"
)

VITAMIN_KEYS <- c(
  "vitamin_a", "vitamin_c", "vitamin_d", "vitamin_e", "vitamin_k",
  "vitamin_b1", "vitamin_b2", "vitamin_b3", "vitamin_b5", "vitamin_b6",
  "vitamin_b7", "vitamin_b9", "vitamin_b12"
)

NUTRIENT_DEFS <- tibble::tibble(
  nutrient_key = c(BASE_NUTRIENT_KEYS, VITAMIN_KEYS),
  label = c(
    "탄수화물", "단백질", "지방", "열량", "칼륨", "인", "나트륨",
    "비타민 A", "비타민 C", "비타민 D", "비타민 E", "비타민 K",
    "비타민 B1", "비타민 B2", "비타민 B3", "비타민 B5",
    "비타민 B6", "비타민 B7", "비타민 B9", "비타민 B12"
  ),
  unit_default = c(
    "g", "g", "g", "kcal", "mg", "mg", "mg",
    NA, NA, NA, NA, NA,
    NA, NA, NA, NA,
    NA, NA, NA, NA
  ),
  order = seq_len(length(c(BASE_NUTRIENT_KEYS, VITAMIN_KEYS)))
)

DEFAULT_MEAL_SLOT <- "lunch_dinner"

MEAL_SLOT_OPTIONS <- tibble::tibble(
  meal_slots = c(
    "breakfast_lunch_dinner",
    "lunch_dinner",
    "breakfast",
    "lunch",
    "dinner"
  ),
  meal_label = c(
    "아침|점심|저녁",
    "점심|저녁",
    "아침",
    "점심",
    "저녁"
  ),
  meal_multiplier = c(3, 2, 1, 1, 1),
  color = c("#f2c267", "#f08b5e", "#f6d58a", "#8fb7e3", "#b18bd5")
)

MEAL_SLOT_CHOICES <- c(
  "아침|점심|저녁 (×3)" = "breakfast_lunch_dinner",
  "점심|저녁 (×2)" = "lunch_dinner",
  "아침 (×1)" = "breakfast",
  "점심 (×1)" = "lunch",
  "저녁 (×1)" = "dinner"
)

NUTRIENT_COLUMN_MAP <- list(
  kcal = c("kcal_100g", "kcal"),
  carbs_g = c("carbs_g_100g", "carb_g_100g", "carbs_g", "carb_g"),
  protein_g = c("protein_g_100g", "protein_g"),
  fat_g = c("fat_g_100g", "fat_g"),
  sodium_mg = c("sodium_mg_100g", "sodium_mg"),
  potassium_mg = c("potassium_mg_100g", "potassium_mg"),
  phosphorus_mg = c("phosphorus_mg_100g", "phosphorus_mg"),
  vitamin_a = c("vitamin_a_ug_100g", "vitA_ug_100g", "vitA_ug", "vitamin_a_ug", "vita_ug"),
  vitamin_c = c("vitamin_c_mg_100g", "vitC_mg_100g", "vitC_mg", "vitamin_c_mg", "vitc_mg"),
  vitamin_d = c("vitamin_d_ug_100g", "vitD_ug_100g", "vitD_ug", "vitamin_d_ug"),
  vitamin_e = c("vitamin_e_mg_100g", "vitE_mg_100g", "vitE_mg", "vitamin_e_mg"),
  vitamin_k = c("vitamin_k_ug_100g", "vitK_ug_100g", "vitK_ug", "vitamin_k_ug"),
  vitamin_b1 = c("thiamin_mg_100g", "vitB1_mg_100g", "vitB1_mg", "thiamin_mg"),
  vitamin_b2 = c("riboflavin_mg_100g", "vitB2_mg_100g", "vitB2_mg", "riboflavin_mg"),
  vitamin_b3 = c("niacin_mg_100g", "vitB3_mg_100g", "vitB3_mg", "niacin_mg"),
  vitamin_b5 = c("pantothenic_acid_mg_100g", "vitB5_mg_100g", "vitB5_mg", "pantothenic_acid_mg"),
  vitamin_b6 = c("vitB6_mg_100g", "vitB6_mg", "pyridoxine_mg_100g", "pyridoxine_mg"),
  vitamin_b7 = c("biotin_ug_100g", "vitB7_ug_100g", "vitB7_ug", "biotin_ug"),
  vitamin_b9 = c("folate_ug_100g", "folate_ug", "vitB9_ug_100g", "vitB9_ug"),
  vitamin_b12 = c("vitB12_ug_100g", "vitB12_ug", "cobalamin_ug_100g", "cobalamin_ug")
)

DEFAULT_RECOMMENDED_VALUES <- c(
  carbs_g = 260,
  protein_g = 75,
  fat_g = 70,
  kcal = 2000,
  potassium_mg = 3500,
  phosphorus_mg = 700,
  sodium_mg = 2000
)

normalize_text <- function(x) {
  stringr::str_to_lower(stringr::str_squish(x))
}

normalize_meal_slots <- function(meal_slots, default_code = DEFAULT_MEAL_SLOT) {
  slots <- tolower(as.character(meal_slots))
  slots[is.na(slots) | slots == ""] <- default_code
  slots <- ifelse(slots %in% MEAL_SLOT_OPTIONS$meal_slots, slots, default_code)
  slots
}

normalize_event_meal_fields <- function(events_tbl, default_code = DEFAULT_MEAL_SLOT) {
  if (is.null(events_tbl)) {
    return(tibble::tibble(
      meal_slots = character(),
      meal_label = character(),
      meal_multiplier = numeric()
    ))
  }
  if (nrow(events_tbl) == 0) {
    return(ensure_columns(
      events_tbl,
      c("meal_slots", "meal_label", "meal_multiplier"),
      default_value = NA
    ))
  }
  events_tbl <- ensure_columns(
    events_tbl,
    c("meal_slots", "meal_label", "meal_multiplier"),
    default_value = NA
  )
  events_tbl$meal_slots <- normalize_meal_slots(events_tbl$meal_slots, default_code)
  info <- MEAL_SLOT_OPTIONS[match(events_tbl$meal_slots, MEAL_SLOT_OPTIONS$meal_slots), ]
  events_tbl$meal_label <- info$meal_label
  events_tbl$meal_multiplier <- info$meal_multiplier
  events_tbl
}

coerce_event_types <- function(events_tbl) {
  if (is.null(events_tbl) || nrow(events_tbl) == 0) {
    return(events_tbl)
  }
  events_tbl <- ensure_columns(
    events_tbl,
    c(
      "event_id", "recipe_id", "recipe_name", "start_date", "end_date",
      "cooking_method", "notes", "meal_slots", "meal_label", "meal_multiplier"
    ),
    default_value = NA
  )
  events_tbl %>%
    mutate(
      event_id = as.character(event_id),
      recipe_id = as.character(recipe_id),
      recipe_name = as.character(recipe_name),
      start_date = as.Date(start_date),
      end_date = as.Date(end_date),
      cooking_method = as.character(cooking_method),
      notes = as.character(notes),
      meal_slots = as.character(meal_slots),
      meal_label = as.character(meal_label),
      meal_multiplier = suppressWarnings(as.numeric(meal_multiplier))
    )
}

meal_color_for_slots <- function(meal_slots) {
  slots <- normalize_meal_slots(meal_slots)
  info <- MEAL_SLOT_OPTIONS[match(slots, MEAL_SLOT_OPTIONS$meal_slots), ]
  info$color
}

format_event_title <- function(recipe_name, meal_label, meal_multiplier) {
  recipe_name <- ifelse(is.na(recipe_name) | recipe_name == "", "레시피", recipe_name)
  meal_label <- ifelse(is.na(meal_label) | meal_label == "", "점심|저녁", meal_label)
  meal_multiplier <- ifelse(is.na(meal_multiplier), 2, meal_multiplier)
  paste0(recipe_name, " ㅣ ", meal_label, " (×", meal_multiplier, ")")
}

generate_event_id <- function() {
  paste0("evt-", format(Sys.time(), "%Y%m%d%H%M%OS3"), "-", sample(1000:9999, 1))
}

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) b else a
}

xml_text_or_empty <- function(node) {
  if (inherits(node, "xml_missing")) {
    ""
  } else {
    xml2::xml_text(node)
  }
}

instructions_list_to_text <- function(instructions) {
  if (is.null(instructions) || length(instructions) == 0) {
    return("")
  }
  if (is.character(instructions)) {
    return(paste(instructions, collapse = "\n"))
  }
  if (!is.list(instructions)) {
    return("")
  }
  extract_step <- function(step) {
    if (is.null(step)) {
      return(NA_character_)
    }
    if (is.character(step)) {
      return(step[1])
    }
    if (is.list(step)) {
      if (!is.null(step$method)) {
        return(as.character(step$method)[1])
      }
      if (!is.null(step$instructions)) {
        return(as.character(step$instructions)[1])
      }
    }
    NA_character_
  }
  lines <- vapply(instructions, extract_step, character(1))
  lines <- stringr::str_squish(lines)
  lines <- lines[!is.na(lines) & lines != ""]
  if (length(lines) == 0) {
    return("")
  }
  paste(lines, collapse = "\n")
}

instructions_text_to_steps <- function(text) {
  if (is.null(text) || length(text) == 0 || all(is.na(text))) {
    return(list())
  }
  text <- paste(text, collapse = "\n")
  lines <- unlist(strsplit(text, "\n", fixed = TRUE))
  lines <- stringr::str_squish(lines)
  lines <- lines[lines != ""]
  if (length(lines) == 0) {
    return(list())
  }
  lapply(seq_along(lines), function(i) {
    list(
      instructions_id = as.character(i),
      method = lines[i]
    )
  })
}

default_no_ingredient_row <- function() {
  tibble::tibble(
    ingredient_id = "",
    ingredient_name = "재료 없음",
    amount_g = NA_real_
  )
}

safe_read_csv <- function(path, default_df) {
  if (file.exists(path)) {
    readr::read_csv(path, show_col_types = FALSE)
  } else {
    default_df
  }
}

ensure_columns <- function(df, cols, default_value = NA) {
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) == 0) {
    return(df)
  }
  for (col in missing_cols) {
    df[[col]] <- default_value
  }
  df
}

infer_unit_from_col <- function(col_name, unit_default) {
  if (is.na(col_name) || col_name == "") {
    return(unit_default)
  }
  if (stringr::str_detect(col_name, "_mg")) {
    return("mg")
  }
  if (stringr::str_detect(col_name, "_ug")) {
    return("ug")
  }
  if (stringr::str_detect(col_name, "kcal")) {
    return("kcal")
  }
  if (!is.na(unit_default)) {
    return(unit_default)
  }
  "단위 미정"
}

build_nutrient_meta <- function(ingredients) {
  cols <- names(ingredients)
  source_cols <- vapply(NUTRIENT_DEFS$nutrient_key, function(key) {
    candidates <- NUTRIENT_COLUMN_MAP[[key]]
    if (is.null(candidates)) {
      return(NA_character_)
    }
    hit <- candidates[candidates %in% cols][1]
    if (length(hit) == 0) NA_character_ else hit
  }, character(1))

  meta <- NUTRIENT_DEFS %>%
    mutate(
      source_col = source_cols,
      unit = vapply(seq_along(source_cols), function(i) {
        infer_unit_from_col(source_cols[i], unit_default[i])
      }, character(1))
    )

  meta %>%
    filter(!is.na(source_col) | nutrient_key %in% BASE_NUTRIENT_KEYS) %>%
    arrange(order)
}

build_default_recommended <- function(nutrient_meta) {
  base_tbl <- tibble::tibble(
    nutrient_key = names(DEFAULT_RECOMMENDED_VALUES),
    value = as.numeric(DEFAULT_RECOMMENDED_VALUES)
  )
  nutrient_meta %>%
    select(nutrient_key) %>%
    left_join(base_tbl, by = "nutrient_key")
}

format_amount <- function(value, unit, digits = 1) {
  unit <- ifelse(is.na(unit) | unit == "", "단위 미정", unit)
  formatted <- paste0(format(round(value, digits), nsmall = digits, trim = TRUE), " ", unit)
  ifelse(is.na(value), "N/A", formatted)
}

empty_family_table <- function() {
  tibble::tibble(
    member_id = character(),
    name = character(),
    sex = character(),
    age = numeric(),
    height_cm = numeric(),
    weight_kg = numeric(),
    diseases = character(),
    activity_level = character()
  )
}

empty_recipe_nutrition <- function(nutrient_keys) {
  empty_cols <- setNames(replicate(length(nutrient_keys), numeric(0), simplify = FALSE), nutrient_keys)
  tibble::tibble(
    recipe_id = character(),
    recipe_name = character(),
    serving_size = numeric(),
    !!!empty_cols
  )
}

empty_recipe_db <- function() {
  tibble::tibble(
    recipe_name = character(),
    cooking_method = character(),
    serving_size = numeric(),
    instructions = character(),
    ingredients = vector("list", 0)
  )
}

prepare_db_ingredients_display <- function(ingredient_tbl, ingredients_master) {
  if (is.null(ingredient_tbl) || nrow(ingredient_tbl) == 0) {
    return(default_no_ingredient_row())
  }
  ingredient_tbl <- ensure_columns(
    ingredient_tbl,
    c("ingredient_id", "ingredient_name", "amount_g"),
    default_value = NA
  )
  if (all(is.na(ingredient_tbl$ingredient_name)) && !all(is.na(ingredient_tbl$ingredient_id))) {
    ingredient_tbl <- ingredient_tbl %>%
      left_join(
        ingredients_master %>% select(ingredient_id, ingredient_name),
        by = "ingredient_id"
      ) %>%
      mutate(ingredient_name = coalesce(ingredient_name.x, ingredient_name.y)) %>%
      select(-any_of(c("ingredient_name.x", "ingredient_name.y")))
  }
  if ("ingredient_name" %in% names(ingredient_tbl)) {
    ingredient_tbl$ingredient_name <- ifelse(
      is.na(ingredient_tbl$ingredient_name) | ingredient_tbl$ingredient_name == "",
      "재료 없음",
      ingredient_tbl$ingredient_name
    )
  }
  ingredient_tbl %>%
    mutate(
      ingredient_id = as.character(ingredient_id),
      amount_g = as.numeric(amount_g)
    ) %>%
    select(ingredient_id, ingredient_name, amount_g)
}

db_has_ingredients <- function(ingredient_tbl) {
  if (is.null(ingredient_tbl) || nrow(ingredient_tbl) == 0) {
    return(FALSE)
  }
  any(!is.na(ingredient_tbl$ingredient_id) & ingredient_tbl$ingredient_id != "") ||
    any(!is.na(ingredient_tbl$amount_g))
}

normalize_recipe_db <- function(db_tbl) {
  if (nrow(db_tbl) == 0) {
    return(empty_recipe_db())
  }
  db_tbl %>%
    mutate(
      recipe_name = as.character(recipe_name),
      cooking_method = ifelse(is.na(cooking_method) | cooking_method == "", "raw", as.character(cooking_method)),
      serving_size = as.numeric(serving_size),
      instructions = as.character(instructions),
      ingredients = lapply(ingredients, function(x) {
        if (is.null(x) || nrow(as.data.frame(x)) == 0) {
          return(tibble::tibble(ingredient_id = character(), amount_g = numeric()))
        }
        df <- as.data.frame(x)
        df <- ensure_columns(df, c("ingredient_id", "amount_g"), default_value = NA)
        df$ingredient_id <- as.character(df$ingredient_id)
        df$amount_g <- as.numeric(df$amount_g)
        df
      })
    )
}

load_recipe_db_json <- function(path) {
  raw_db <- jsonlite::read_json(path, simplifyVector = FALSE)
  recipes <- raw_db$recipes
  if (is.null(recipes) || length(recipes) == 0) {
    return(empty_recipe_db())
  }
  tbl <- tibble::tibble(
    recipe_name = vapply(recipes, function(x) x$recipe_name %||% "", character(1)),
    cooking_method = vapply(recipes, function(x) x$cooking_method %||% "raw", character(1)),
    serving_size = vapply(recipes, function(x) x$serving_size %||% 1, numeric(1)),
    instructions = vapply(recipes, function(x) {
      instructions_list_to_text(x$instructions)
    }, character(1)),
    ingredients = lapply(recipes, function(x) {
      ing <- x$ingredients
      if (is.null(ing) || length(ing) == 0) {
        return(tibble::tibble(ingredient_id = character(), amount_g = numeric()))
      }
      df <- as.data.frame(ing, stringsAsFactors = FALSE)
      df <- ensure_columns(df, c("ingredient_id", "amount_g"), default_value = NA)
      df$ingredient_id <- as.character(df$ingredient_id)
      df$amount_g <- as.numeric(df$amount_g)
      df
    })
  )
  normalize_recipe_db(tbl)
}

load_recipe_db_xml <- function(path) {
  xml <- xml2::read_xml(path)
  recipes <- xml2::xml_find_all(xml, ".//recipe")
  if (length(recipes) == 0) {
    return(empty_recipe_db())
  }
  tbl <- tibble::tibble(
    recipe_name = vapply(recipes, function(node) xml_text_or_empty(xml2::xml_find_first(node, "recipe_name")), character(1)),
    cooking_method = vapply(recipes, function(node) xml_text_or_empty(xml2::xml_find_first(node, "cooking_method")), character(1)),
    serving_size = vapply(recipes, function(node) xml_text_or_empty(xml2::xml_find_first(node, "serving_size")), character(1)),
    instructions = vapply(recipes, function(node) xml_text_or_empty(xml2::xml_find_first(node, "instructions")), character(1)),
    ingredients = lapply(recipes, function(node) {
      ing_nodes <- xml2::xml_find_all(node, ".//ingredients/ingredient")
      if (length(ing_nodes) == 0) {
        return(tibble::tibble(ingredient_id = character(), amount_g = numeric()))
      }
      data.frame(
        ingredient_id = vapply(ing_nodes, function(x) xml_text_or_empty(xml2::xml_find_first(x, "ingredient_id")), character(1)),
        amount_g = vapply(ing_nodes, function(x) xml_text_or_empty(xml2::xml_find_first(x, "amount_g")), character(1)),
        stringsAsFactors = FALSE
      )
    })
  )
  tbl$serving_size <- as.numeric(tbl$serving_size)
  normalize_recipe_db(tbl)
}

recipe_db_to_json <- function(db_tbl) {
  recipes_list <- lapply(seq_len(nrow(db_tbl)), function(i) {
    row <- db_tbl[i, ]
    ing_tbl <- row$ingredients[[1]]
    list(
      recipe_name = row$recipe_name,
      cooking_method = row$cooking_method,
      serving_size = row$serving_size,
      ingredients = if (is.null(ing_tbl) || nrow(ing_tbl) == 0) {
        list()
      } else {
        lapply(seq_len(nrow(ing_tbl)), function(j) {
          list(
            ingredient_id = ing_tbl$ingredient_id[j],
            amount_g = ing_tbl$amount_g[j]
          )
        })
      },
      instructions = instructions_text_to_steps(row$instructions)
    )
  })
  jsonlite::toJSON(list(recipes = recipes_list), pretty = TRUE, auto_unbox = TRUE)
}

recipe_db_to_xml <- function(db_tbl) {
  root <- xml2::xml_new_root("recipes")
  if (nrow(db_tbl) == 0) {
    return(root)
  }
  for (i in seq_len(nrow(db_tbl))) {
    row <- db_tbl[i, ]
    recipe_node <- xml2::xml_add_child(root, "recipe")
    xml2::xml_add_child(recipe_node, "recipe_name", row$recipe_name)
    xml2::xml_add_child(recipe_node, "cooking_method", row$cooking_method)
    xml2::xml_add_child(recipe_node, "serving_size", as.character(row$serving_size))
    ingredients_node <- xml2::xml_add_child(recipe_node, "ingredients")
    ing_tbl <- row$ingredients[[1]]
    if (!is.null(ing_tbl) && nrow(ing_tbl) > 0) {
      for (j in seq_len(nrow(ing_tbl))) {
        ing_node <- xml2::xml_add_child(ingredients_node, "ingredient")
        xml2::xml_add_child(ing_node, "ingredient_id", ing_tbl$ingredient_id[j])
        xml2::xml_add_child(ing_node, "amount_g", as.character(ing_tbl$amount_g[j]))
      }
    }
    xml2::xml_add_child(recipe_node, "instructions", row$instructions)
  }
  root
}

calculate_bmi <- function(weight_kg, height_cm) {
  if (is.na(weight_kg) || is.na(height_cm) || height_cm <= 0) {
    return(NA_real_)
  }
  height_m <- height_cm / 100
  weight_kg / (height_m ^ 2)
}

classify_bmi <- function(bmi_value) {
  if (is.na(bmi_value)) {
    return(NA_character_)
  }
  if (bmi_value < 18.5) {
    "저체중"
  } else if (bmi_value < 25) {
    "정상"
  } else if (bmi_value < 30) {
    "과체중"
  } else {
    "비만"
  }
}

normalize_ingredients <- function(df) {
  if (nrow(df) == 0) {
    return(df)
  }
  if (!"kcal_100g" %in% names(df) && "kcal" %in% names(df)) {
    df <- df %>% rename(kcal_100g = kcal)
  }
  if (!"protein_g_100g" %in% names(df) && "protein_g" %in% names(df)) {
    df <- df %>% rename(protein_g_100g = protein_g)
  }
  if (!"fat_g_100g" %in% names(df) && "fat_g" %in% names(df)) {
    df <- df %>% rename(fat_g_100g = fat_g)
  }
  if (!"carbs_g_100g" %in% names(df)) {
    if ("carbs_g" %in% names(df)) {
      df <- df %>% rename(carbs_g_100g = carbs_g)
    } else if ("carb_g" %in% names(df)) {
      df <- df %>% rename(carbs_g_100g = carb_g)
    }
  }
  if (!"fiber_g_100g" %in% names(df) && "fiber_g" %in% names(df)) {
    df <- df %>% rename(fiber_g_100g = fiber_g)
  }
  if (!"sodium_mg_100g" %in% names(df) && "sodium_mg" %in% names(df)) {
    df <- df %>% rename(sodium_mg_100g = sodium_mg)
  }
  if (!"potassium_mg_100g" %in% names(df) && "potassium_mg" %in% names(df)) {
    df <- df %>% rename(potassium_mg_100g = potassium_mg)
  }
  if (!"phosphorus_mg_100g" %in% names(df) && "phosphorus_mg" %in% names(df)) {
    df <- df %>% rename(phosphorus_mg_100g = phosphorus_mg)
  }
  df <- ensure_columns(
    df,
    c(
      "ingredient_id", "ingredient_name", "kcal_100g", "protein_g_100g",
      "fat_g_100g", "carbs_g_100g", "fiber_g_100g", "sodium_mg_100g",
      "potassium_mg_100g", "phosphorus_mg_100g"
    ),
    default_value = NA
  )
  df
}

build_dummy_ingredients <- function() {
  tibble::tibble(
    ingredient_id = c("1", "2", "3", "4"),
    ingredient_name = c("닭가슴살", "현미밥", "브로콜리", "올리브오일"),
    kcal_100g = c(165, 123, 34, 884),
    protein_g_100g = c(31, 2.7, 2.8, 0),
    fat_g_100g = c(3.6, 1, 0.4, 100),
    carbs_g_100g = c(0, 25.6, 6.6, 0),
    fiber_g_100g = c(0, 1.8, 2.6, 0),
    sodium_mg_100g = c(74, 5, 33, 2),
    potassium_mg_100g = c(256, 43, 316, 1),
    phosphorus_mg_100g = c(223, 77, 66, 0)
  )
}

build_dummy_recipes <- function() {
  tibble::tibble(
    recipe_id = c("101", "101", "101", "102", "102", "103", "103"),
    recipe_name = c(
      "닭가슴살 현미볼", "닭가슴살 현미볼", "닭가슴살 현미볼",
      "브로콜리 볶음", "브로콜리 볶음",
      "닭가슴살 샐러드", "닭가슴살 샐러드"
    ),
    category1 = c("가금류", "가금류", "가금류", "채식", "채식", "가금류", "가금류"),
    category2 = c("한국", "한국", "한국", "한국", "한국", "서양", "서양"),
    serving_size = c(1, 1, 1, 1, 1, 1, 1),
    ingredient_id = c("1", "2", "4", "3", "4", "1", "3"),
    amount_g = c(120, 180, 5, 150, 8, 100, 120),
    instructions = c(
      "닭가슴살과 현미밥을 볼에 담습니다.",
      "닭가슴살과 현미밥을 볼에 담습니다.",
      "올리브오일을 살짝 둘러주세요.",
      "브로콜리를 볶습니다.",
      "올리브오일로 향을 더합니다.",
      "닭가슴살과 브로콜리를 섞습니다.",
      "가볍게 버무려 주세요."
    )
  )
}

build_dummy_disease_rules <- function() {
  tibble::tibble(
    disease_code = c("CKD4", "CKD4", "CKD4", "DM2", "DM2", "HTN"),
    nutrient_key = c("protein_g", "sodium_mg", "potassium_mg", "carbs_g", "kcal", "sodium_mg"),
    rule_type = c("multiply", "max", "max", "multiply", "multiply", "max"),
    value = c(0.8, 2000, 2000, 0.9, 0.95, 1500),
    value2 = NA_real_,
    note = c(
      "신장질환 단백질 제한",
      "나트륨 상한",
      "칼륨 상한",
      "탄수화물 조절",
      "열량 약간 감소",
      "고혈압 나트륨 제한"
    )
  )
}

build_dummy_cooking_loss <- function() {
  tibble::tibble(
    method = c(
      "raw", "boil", "boil", "boil", "steam", "grill", "fry", "microwave"
    ),
    nutrient_key = c(
      "all", "all", "vitamin_c", "potassium_mg", "all", "all", "all", "all"
    ),
    loss_rate = c(
      0, 0.1, 0.4, 0.2, 0.08, 0.12, -0.05, 0.05
    ),
    note = c(
      "기본 손실 없음",
      "삶기 기본 손실",
      "비타민 C 손실",
      "칼륨 손실",
      "찜 기본 손실",
      "굽기 기본 손실",
      "튀김 흡수",
      "전자레인지 손실"
    )
  )
}

ensure_mock_recipe_db <- function(path) {
  if (file.exists(path)) {
    return("")
  }
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    message("jsonlite not installed; cannot create mock recipe DB.")
    return("레시피 DB 자동 생성 실패: jsonlite 패키지가 필요합니다.")
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  mock_db <- list(
    recipes = list(
      list(
        recipe_name = "RECIPE 001",
        cooking_method = "stir_fry",
        serving_size = 1,
        instructions = list(
          list(instructions_id = "1", method = "재료를 썬다."),
          list(instructions_id = "2", method = "재료를 물에 넣고 끓인다.")
        )
      ),
      list(
        recipe_name = "RECIPE 002",
        cooking_method = "boil",
        serving_size = 1,
        instructions = list(
          list(instructions_id = "1", method = "재료를 썬다."),
          list(instructions_id = "2", method = "재료를 기름에 넣고 튀긴다.")
        )
      )
    )
  )
  json_text <- jsonlite::toJSON(mock_db, pretty = TRUE, auto_unbox = TRUE)
  writeLines(json_text, path)
  "레시피 DB 예시 파일을 생성했습니다."
}

load_ingredients <- function() {
  path <- file.path(DATA_DIR, "ingredients_nutrition.csv")
  ingredients <- safe_read_csv(path, build_dummy_ingredients())
  ingredients <- normalize_ingredients(ingredients)
  ingredients %>% mutate(ingredient_id = as.character(ingredient_id))
}

load_recipes <- function(ingredients) {
  primary_path <- file.path(DATA_DIR, "recipes_long.csv")
  alt_path <- file.path(DATA_DIR, "recipes.csv")
  recipes <- NULL
  source_path <- NULL
  recipes_raw <- NULL
  if (file.exists(primary_path)) {
    recipes <- tryCatch(
      readr::read_csv(primary_path, show_col_types = FALSE),
      error = function(e) {
        message("recipes_long.csv load failed: ", e$message)
        NULL
      }
    )
    source_path <- primary_path
  } else if (file.exists(alt_path)) {
    recipes <- tryCatch(
      readr::read_csv(alt_path, show_col_types = FALSE),
      error = function(e) {
        message("recipes.csv load failed: ", e$message)
        NULL
      }
    )
    source_path <- alt_path
  }
  if (is.null(recipes)) {
    message("recipes CSV missing; using dummy recipes.")
    recipes <- build_dummy_recipes()
  }
  recipes_raw <- recipes

  if ("servings" %in% names(recipes) && !"serving_size" %in% names(recipes)) {
    recipes <- recipes %>% rename(serving_size = servings)
  } else if ("servings" %in% names(recipes) && "serving_size" %in% names(recipes)) {
    if (all(is.na(recipes$serving_size))) {
      recipes$serving_size <- recipes$servings
    }
  }

  recipes <- ensure_columns(
    recipes,
    c(
      "recipe_id", "recipe_name", "serving_size", "ingredient_id", "amount_g",
      "instructions", "category1", "category2"
    ),
    default_value = NA
  )

  mock_categories <- function(recipes_tbl) {
    recipe_keys <- recipes_tbl %>%
      mutate(recipe_name = as.character(recipe_name)) %>%
      filter(!is.na(recipe_name) & recipe_name != "") %>%
      distinct(recipe_name) %>%
      arrange(recipe_name)
    if (nrow(recipe_keys) == 0) {
      return(tibble::tibble(recipe_name = character(), cat1 = character(), cat2 = character()))
    }
    cat1 <- rep(c("육류", "생선", "가금류", "채식"), length.out = nrow(recipe_keys))
    cat2 <- rep(c("한국", "일본", "중국", "이탈리아"), length.out = nrow(recipe_keys))
    tibble::tibble(recipe_name = recipe_keys$recipe_name, cat1 = cat1, cat2 = cat2)
  }

  category_map <- mock_categories(recipes)
  if (nrow(category_map) > 0) {
    recipes <- recipes %>%
      left_join(category_map, by = "recipe_name") %>%
      mutate(
        category1 = ifelse(is.na(category1) | category1 == "", cat1, category1),
        category2 = ifelse(is.na(category2) | category2 == "", cat2, category2)
      ) %>%
      select(-cat1, -cat2)
  }

  if (!"ingredient_id" %in% names(recipes) || all(is.na(recipes$ingredient_id))) {
    if ("ingredient_name" %in% names(recipes)) {
      recipes <- recipes %>%
        left_join(
          ingredients %>% select(ingredient_id, ingredient_name),
          by = "ingredient_name"
        )
      if ("ingredient_id.x" %in% names(recipes)) {
        recipes <- recipes %>%
          mutate(ingredient_id = coalesce(ingredient_id.x, ingredient_id.y)) %>%
          select(-ingredient_id.x, -ingredient_id.y)
      }
    }
  }

  if (!"cooking_method" %in% names(recipes)) {
    recipes$cooking_method <- "raw"
  }
  recipes$cooking_method <- tolower(as.character(recipes$cooking_method))
  recipes$cooking_method <- ifelse(
    is.na(recipes$cooking_method) | recipes$cooking_method == "",
    "raw",
    recipes$cooking_method
  )

  recipes <- recipes %>%
    mutate(
      recipe_id = as.character(recipe_id),
      ingredient_id = as.character(ingredient_id),
      serving_size = ifelse(is.na(serving_size), 1, serving_size),
      amount_g = as.numeric(amount_g),
      cooking_method = as.character(cooking_method),
      category1 = ifelse(is.na(category1) | category1 == "", "미분류", as.character(category1)),
      category2 = ifelse(is.na(category2) | category2 == "", "미분류", as.character(category2))
    )

  if (!is.null(source_path) && identical(source_path, primary_path)) {
    needs_write <- FALSE
    if (is.null(recipes_raw) || nrow(recipes_raw) == 0) {
      needs_write <- FALSE
    } else {
      if (!"category1" %in% names(recipes_raw) || !"category2" %in% names(recipes_raw)) {
        needs_write <- TRUE
      } else if (
        any(is.na(recipes_raw$category1) | recipes_raw$category1 == "") ||
        any(is.na(recipes_raw$category2) | recipes_raw$category2 == "")
      ) {
        needs_write <- TRUE
      }
    }
    if (needs_write) {
      tryCatch(
        readr::write_csv(recipes, source_path),
        error = function(e) {
          message("recipes_long.csv category update failed: ", e$message)
        }
      )
    }
  }

  if (nrow(recipes) == 0 || all(is.na(recipes$recipe_name)) || all(recipes$recipe_name == "")) {
    message("recipes CSV has no usable rows; using dummy recipes.")
    recipes <- build_dummy_recipes()
  }

  recipes
}

load_disease_rules <- function() {
  path <- file.path(DATA_DIR, "disease_nutrition_rules.csv")
  rules <- safe_read_csv(path, build_dummy_disease_rules())
  rules <- ensure_columns(
    rules,
    c("disease_code", "nutrient_key", "rule_type", "value", "value2", "note"),
    default_value = NA
  )
  rules %>%
    mutate(
      disease_code = as.character(disease_code),
      nutrient_key = as.character(nutrient_key),
      rule_type = tolower(as.character(rule_type)),
      value = as.numeric(value),
      value2 = as.numeric(value2)
    )
}

load_cooking_loss <- function() {
  path <- file.path(DATA_DIR, "cooking_method_loss.csv")
  loss_tbl <- safe_read_csv(path, build_dummy_cooking_loss())
  loss_tbl <- ensure_columns(
    loss_tbl,
    c("method", "nutrient_key", "loss_rate", "note"),
    default_value = NA
  )
  loss_tbl %>%
    mutate(
      method = tolower(as.character(method)),
      nutrient_key = tolower(as.character(nutrient_key)),
      loss_rate = as.numeric(loss_rate)
    )
}

load_recipes_long_db <- function(ingredients, recipes_fallback) {
  long_path <- file.path(DATA_DIR, "recipes_long.csv")
  if (file.exists(long_path)) {
    long_df <- safe_read_csv(long_path, tibble::tibble())
  } else {
    long_df <- recipes_fallback
  }
  if (nrow(long_df) == 0) {
    return(tibble::tibble(
      recipe_name = character(),
      ingredient_id = character(),
      ingredient_name = character(),
      amount_g = numeric()
    ))
  }
  long_df <- ensure_columns(
    long_df,
    c("recipe_name", "ingredient_id", "amount_g", "ingredient_name"),
    default_value = NA
  )
  if (all(is.na(long_df$ingredient_id)) && !all(is.na(long_df$ingredient_name))) {
    long_df <- long_df %>%
      left_join(
        ingredients %>% select(ingredient_id, ingredient_name),
        by = "ingredient_name"
      ) %>%
      mutate(ingredient_id = coalesce(ingredient_id.x, ingredient_id.y)) %>%
      select(-ingredient_id.x, -ingredient_id.y)
  }
  if (all(is.na(long_df$ingredient_name)) && !all(is.na(long_df$ingredient_id))) {
    long_df <- long_df %>%
      left_join(
        ingredients %>% select(ingredient_id, ingredient_name),
        by = "ingredient_id"
      ) %>%
      mutate(ingredient_name = coalesce(ingredient_name.x, ingredient_name.y)) %>%
      select(-any_of(c("ingredient_name.x", "ingredient_name.y")))
  }
  long_df %>%
    mutate(
      recipe_name = as.character(recipe_name),
      ingredient_id = as.character(ingredient_id),
      ingredient_name = as.character(ingredient_name),
      amount_g = as.numeric(amount_g)
    ) %>%
    filter(!is.na(recipe_name), recipe_name != "") %>%
    select(recipe_name, ingredient_id, ingredient_name, amount_g)
}

apply_cooking_loss <- function(nutrient_data, method = NULL, loss_table) {
  if (is.null(loss_table) || nrow(loss_table) == 0) {
    return(nutrient_data)
  }
  if (is.data.frame(nutrient_data)) {
    data_tbl <- nutrient_data
    if (is.null(method)) {
      if (!"method" %in% names(data_tbl)) {
        stop("cooking method column is missing.")
      }
    } else {
      data_tbl$method <- method
    }
    data_tbl$method <- tolower(as.character(data_tbl$method))
    data_tbl$method <- ifelse(is.na(data_tbl$method) | data_tbl$method == "", "raw", data_tbl$method)

    default_rates <- loss_table %>%
      filter(.data$nutrient_key == "all") %>%
      select(method, default_rate = loss_rate)
    specific_rates <- loss_table %>%
      filter(.data$nutrient_key != "all") %>%
      select(method, nutrient_key, loss_rate)

    data_tbl %>%
      left_join(specific_rates, by = c("method", "nutrient_key")) %>%
      left_join(default_rates, by = "method") %>%
      mutate(
        loss_rate = ifelse(!is.na(loss_rate), loss_rate, ifelse(!is.na(default_rate), default_rate, 0)),
        adjusted_value = ifelse(is.na(value), NA_real_, value * (1 - loss_rate))
      ) %>%
      select(-default_rate)
  } else {
    method <- tolower(as.character(method))
    if (is.na(method) || method == "") {
      method <- "raw"
    }
    method_rules <- loss_table %>% filter(.data$method == method)
    if (nrow(method_rules) == 0) {
      return(nutrient_data)
    }
    default_rate <- method_rules %>%
      filter(.data$nutrient_key == "all") %>%
      slice_head(n = 1) %>%
      pull(loss_rate)
    if (length(default_rate) == 0 || is.na(default_rate)) {
      default_rate <- 0
    }
    adjusted <- nutrient_data
    for (key in names(nutrient_data)) {
      raw_value <- nutrient_data[[key]]
      if (is.na(raw_value)) {
        adjusted[[key]] <- NA_real_
        next
      }
      specific_rate <- method_rules %>%
        filter(.data$nutrient_key == key) %>%
        slice_head(n = 1) %>%
        pull(loss_rate)
      if (length(specific_rate) == 0 || is.na(specific_rate)) {
        specific_rate <- default_rate
      }
      adjusted[[key]] <- raw_value * (1 - specific_rate)
    }
    adjusted
  }
}

calculate_recipe_nutrition <- function(recipes, ingredients, nutrient_meta, loss_table) {
  nutrient_keys <- nutrient_meta$nutrient_key
  if (nrow(recipes) == 0) {
    return(empty_recipe_nutrition(nutrient_keys))
  }
  merged <- recipes %>% left_join(ingredients, by = "ingredient_id")

  keys_with_data <- nutrient_meta$nutrient_key[!is.na(nutrient_meta$source_col)]
  for (i in seq_len(nrow(nutrient_meta))) {
    nutrient_key <- nutrient_meta$nutrient_key[i]
    source_col <- nutrient_meta$source_col[i]
    if (!is.na(source_col) && source_col %in% names(merged)) {
      merged[[nutrient_key]] <- merged[[source_col]] * merged$amount_g / 100
    } else if (nutrient_key %in% keys_with_data) {
      merged[[nutrient_key]] <- NA_real_
    }
  }

  if (length(keys_with_data) == 0) {
    return(empty_recipe_nutrition(nutrient_keys))
  }

  nutrient_long <- merged %>%
    select(recipe_id, recipe_name, serving_size, method = cooking_method, all_of(keys_with_data)) %>%
    pivot_longer(
      cols = all_of(keys_with_data),
      names_to = "nutrient_key",
      values_to = "value"
    )

  adjusted_long <- apply_cooking_loss(nutrient_long, method = NULL, loss_table = loss_table)
  if (!"adjusted_value" %in% names(adjusted_long)) {
    adjusted_long$adjusted_value <- adjusted_long$value
  }

  adjusted_summary <- adjusted_long %>%
    group_by(recipe_id, recipe_name, serving_size, nutrient_key) %>%
    summarize(value = sum(adjusted_value, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = nutrient_key, values_from = value)

  adjusted_summary <- ensure_columns(
    adjusted_summary,
    c("recipe_id", "recipe_name", "serving_size", nutrient_keys),
    default_value = NA
  )

  adjusted_summary %>%
    select(recipe_id, recipe_name, serving_size, all_of(nutrient_keys))
}

activity_factor <- function(level) {
  level <- tolower(as.character(level))
  dplyr::case_when(
    level == "light" ~ 1.375,
    level == "moderate" ~ 1.55,
    level == "active" ~ 1.725,
    TRUE ~ 1.2
  )
}

calculate_baseline <- function(member) {
  sex <- tolower(as.character(member$sex))
  weight <- as.numeric(member$weight_kg)
  height <- as.numeric(member$height_cm)
  age <- as.numeric(member$age)

  if (is.na(weight) || is.na(height) || is.na(age)) {
    kcal <- DEFAULT_RECOMMENDED_VALUES[["kcal"]]
  } else {
    bmr <- 10 * weight + 6.25 * height - 5 * age
    bmr <- ifelse(sex == "male", bmr + 5, bmr - 161)
    kcal <- bmr * activity_factor(member$activity_level)
  }

  protein_g <- kcal * 0.2 / 4
  carbs_g <- kcal * 0.5 / 4
  fat_g <- kcal * 0.3 / 9

  tibble::tibble(
    nutrient_key = BASE_NUTRIENT_KEYS,
    value = c(
      carbs_g,
      protein_g,
      fat_g,
      kcal,
      3500,
      700,
      2000
    )
  )
}

parse_diseases <- function(disease_str) {
  if (is.null(disease_str) || length(disease_str) == 0 || is.na(disease_str)) {
    return(character())
  }
  if (is.character(disease_str)) {
    vals <- unlist(strsplit(disease_str, ","))
    vals <- stringr::str_trim(vals)
    vals[vals != ""]
  } else {
    character()
  }
}

apply_rules_to_value <- function(value, rules) {
  if (is.na(value) || nrow(rules) == 0) {
    return(value)
  }

  set_vals <- rules %>% filter(rule_type == "set") %>% pull(value)
  if (length(set_vals) > 0) {
    value <- min(set_vals, na.rm = TRUE)
  }

  mult_vals <- rules %>% filter(rule_type == "multiply") %>% pull(value)
  if (length(mult_vals) > 0) {
    value <- value * prod(mult_vals)
  }

  add_vals <- rules %>% filter(rule_type == "add") %>% pull(value)
  if (length(add_vals) > 0) {
    value <- value + sum(add_vals)
  }

  range_rules <- rules %>% filter(rule_type == "range")
  if (nrow(range_rules) > 0) {
    lower <- suppressWarnings(max(range_rules$value, na.rm = TRUE))
    upper <- suppressWarnings(min(range_rules$value2, na.rm = TRUE))
    if (is.finite(lower) && is.finite(upper)) {
      value <- min(max(value, lower), upper)
    }
  }

  min_vals <- rules %>% filter(rule_type == "min") %>% pull(value)
  if (length(min_vals) > 0) {
    value <- max(value, max(min_vals, na.rm = TRUE))
  }

  max_vals <- rules %>% filter(rule_type == "max") %>% pull(value)
  if (length(max_vals) > 0) {
    value <- min(value, min(max_vals, na.rm = TRUE))
  }

  value
}

apply_disease_rules <- function(baseline_tbl, disease_codes, rules_df) {
  if (length(disease_codes) == 0 || nrow(baseline_tbl) == 0) {
    return(baseline_tbl %>% mutate(adjusted_value = value))
  }

  rules <- rules_df %>% filter(disease_code %in% disease_codes)
  if (nrow(rules) == 0) {
    return(baseline_tbl %>% mutate(adjusted_value = value))
  }

  adjusted_vals <- vapply(seq_len(nrow(baseline_tbl)), function(i) {
    row <- baseline_tbl[i, ]
    relevant <- rules %>% filter(nutrient_key == row$nutrient_key)
    apply_rules_to_value(row$value, relevant)
  }, numeric(1))

  baseline_tbl %>% mutate(adjusted_value = adjusted_vals)
}

expand_event_dates <- function(start_date, end_date) {
  if (is.null(start_date) || is.na(start_date)) {
    return(as.Date(character()))
  }
  if (is.null(end_date) || is.na(end_date) || end_date < start_date) {
    end_date <- start_date
  }
  seq(as.Date(start_date), as.Date(end_date), by = "day")
}

calculate_intake_average <- function(events,
                                     recipe_nutrition_raw,
                                     loss_table,
                                     recipe_methods,
                                     range_start,
                                     range_end,
                                     nutrient_keys) {
  if (nrow(events) == 0) {
    return(tibble::tibble(nutrient_key = nutrient_keys, actual_avg = 0))
  }

  events <- normalize_event_meal_fields(events)

  range_dates <- seq(range_start, range_end, by = "day")
  if (length(range_dates) == 0) {
    return(tibble::tibble(nutrient_key = nutrient_keys, actual_avg = 0))
  }

  expanded <- lapply(seq_len(nrow(events)), function(i) {
    event <- events[i, ]
    dates <- expand_event_dates(event$start_date, event$end_date)
    if (length(dates) == 0) {
      return(NULL)
    }
    method_val <- if ("cooking_method" %in% names(event)) event$cooking_method else NA_character_
    multiplier_val <- if ("meal_multiplier" %in% names(event)) as.numeric(event$meal_multiplier) else NA_real_
    if (is.na(multiplier_val) || multiplier_val <= 0) {
      multiplier_val <- 1
    }
    tibble::tibble(
      date = dates,
      recipe_id = as.character(event$recipe_id),
      cooking_method = as.character(method_val),
      meal_multiplier = multiplier_val
    )
  })
  expanded <- dplyr::bind_rows(expanded)

  if (nrow(expanded) == 0) {
    return(tibble::tibble(nutrient_key = nutrient_keys, actual_avg = 0))
  }

  expanded <- expanded %>% filter(date %in% range_dates)
  if (nrow(expanded) == 0) {
    return(tibble::tibble(nutrient_key = nutrient_keys, actual_avg = 0))
  }

  recipe_methods <- recipe_methods %>%
    mutate(
      cooking_method = tolower(as.character(cooking_method)),
      cooking_method = ifelse(is.na(cooking_method) | cooking_method == "", "raw", cooking_method)
    )
  expanded <- expanded %>%
    left_join(recipe_methods, by = "recipe_id") %>%
    mutate(
      cooking_method = ifelse(
        is.na(cooking_method.x) | cooking_method.x == "",
        cooking_method.y,
        cooking_method.x
      ),
      cooking_method = ifelse(is.na(cooking_method) | cooking_method == "", "raw", cooking_method)
    ) %>%
    select(-cooking_method.x, -cooking_method.y)

  recipe_long <- recipe_nutrition_raw %>%
    select(recipe_id, all_of(nutrient_keys)) %>%
    pivot_longer(
      cols = all_of(nutrient_keys),
      names_to = "nutrient_key",
      values_to = "per_serving"
    )
  if (nrow(recipe_long) == 0) {
    return(tibble::tibble(nutrient_key = nutrient_keys, actual_avg = 0))
  }

  expanded_long <- expanded %>%
    left_join(recipe_long, by = "recipe_id") %>%
    mutate(method = cooking_method, value = per_serving * meal_multiplier) %>%
    select(method, nutrient_key, value)

  adjusted_long <- apply_cooking_loss(expanded_long, method = NULL, loss_table = loss_table)
  if (!"adjusted_value" %in% names(adjusted_long)) {
    adjusted_long$adjusted_value <- adjusted_long$value
  }

  totals <- adjusted_long %>%
    group_by(nutrient_key) %>%
    summarize(total = sum(adjusted_value, na.rm = TRUE), .groups = "drop")

  totals %>%
    right_join(
      tibble::tibble(nutrient_key = nutrient_keys),
      by = "nutrient_key"
    ) %>%
    mutate(
      total = replace_na(total, 0),
      actual_avg = total / length(range_dates)
    ) %>%
    select(nutrient_key, actual_avg)
}

parse_event_payload <- function(payload) {
  if (is.null(payload$id)) {
    return(NULL)
  }
  # FullCalendar end is exclusive; store inclusive dates internally.
  start_date <- as.Date(payload$start)
  if (is.na(start_date)) {
    return(NULL)
  }
  end_date <- if (is.null(payload$end) || is.na(payload$end) || payload$end == "") {
    start_date
  } else {
    as.Date(payload$end) - 1
  }
  if (is.na(end_date) || end_date < start_date) {
    end_date <- start_date
  }
  recipe_name <- as.character(payload$recipe_name)
  if (is.na(recipe_name) || recipe_name == "") {
    recipe_name <- as.character(payload$title)
  }
  meal_slots <- payload$meal_slots
  if (is.null(meal_slots) || length(meal_slots) == 0) {
    meal_slots <- payload$meal_code
  }
  if (is.null(meal_slots) || length(meal_slots) == 0) {
    meal_slots <- NA_character_
  }
  meal_slots <- as.character(meal_slots)
  meal_label <- payload$meal_label
  if (is.null(meal_label) || length(meal_label) == 0) {
    meal_label <- NA_character_
  }
  meal_label <- as.character(meal_label)
  meal_multiplier <- payload$meal_multiplier
  if (is.null(meal_multiplier) || length(meal_multiplier) == 0) {
    meal_multiplier <- NA_real_
  }
  meal_multiplier <- suppressWarnings(as.numeric(meal_multiplier))
  tibble::tibble(
    event_id = as.character(payload$id),
    recipe_id = as.character(payload$recipe_id),
    recipe_name = recipe_name,
    start_date = start_date,
    end_date = end_date,
    meal_slots = meal_slots,
    meal_label = meal_label,
    meal_multiplier = meal_multiplier
  )
}

parse_calendar_range <- function(range_input) {
  if (!is.null(range_input$start)) {
    start_date <- as.Date(range_input$start)
    end_exclusive <- as.Date(range_input$end)
    if (is.na(start_date)) {
      start_date <- Sys.Date()
    }
    if (is.na(end_exclusive)) {
      end_date <- start_date
    } else {
      end_date <- end_exclusive - 1
    }
  } else {
    start_date <- Sys.Date()
    end_date <- start_date
  }
  if (is.na(end_date) || end_date < start_date) {
    end_date <- start_date
  }
  list(start = start_date, end = end_date)
}

events_in_range <- function(events, range_start, range_end) {
  if (nrow(events) == 0) {
    return(events)
  }
  events %>% filter(start_date <= range_end, end_date >= range_start)
}

expand_events_daily <- function(events) {
  if (nrow(events) == 0) {
    return(tibble::tibble(date = as.Date(character()), recipe_name = character(), recipe_id = character()))
  }
  rows <- lapply(seq_len(nrow(events)), function(i) {
    row <- events[i, ]
    dates <- expand_event_dates(row$start_date, row$end_date)
    if (length(dates) == 0) {
      return(NULL)
    }
    tibble::tibble(
      date = dates,
      recipe_name = as.character(row$recipe_name),
      recipe_id = as.character(row$recipe_id)
    )
  })
  bind_rows(rows)
}

monthly_event_table <- function(events, month_start) {
  month_start <- as.Date(month_start)
  month_end <- (month_start %m+% months(1)) - 1
  expanded <- expand_events_daily(events) %>%
    filter(date >= month_start, date <= month_end)
  if (nrow(expanded) == 0) {
    return(tibble::tibble(date = as.Date(character()), recipes = character()))
  }
  expanded %>%
    group_by(date) %>%
    summarize(recipes = paste(unique(recipe_name), collapse = "\n"), .groups = "drop") %>%
    arrange(date)
}

calculate_monthly_ingredient_summary <- function(events, recipes, ingredients, month_start) {
  month_start <- as.Date(month_start)
  month_end <- (month_start %m+% months(1)) - 1
  month_events <- events_in_range(events, month_start, month_end)
  if (nrow(month_events) == 0) {
    return(tibble::tibble(
      ingredient_id = character(),
      ingredient_name = character(),
      total_amount_g = numeric()
    ))
  }
  expanded <- expand_events_daily(month_events) %>%
    filter(date >= month_start, date <= month_end)
  if (nrow(expanded) == 0) {
    return(tibble::tibble(
      ingredient_id = character(),
      ingredient_name = character(),
      total_amount_g = numeric()
    ))
  }
  recipe_counts <- expanded %>%
    count(recipe_id, name = "servings")
  recipe_ingredients <- recipes %>%
    select(recipe_id, ingredient_id, amount_g) %>%
    mutate(amount_g = as.numeric(amount_g))
  totals <- recipe_counts %>%
    left_join(recipe_ingredients, by = "recipe_id") %>%
    group_by(ingredient_id) %>%
    summarize(total_amount_g = sum(amount_g * servings, na.rm = TRUE), .groups = "drop") %>%
    left_join(
      ingredients %>% select(ingredient_id, ingredient_name),
      by = "ingredient_id"
    ) %>%
    relocate(ingredient_name, .after = ingredient_id)
  totals
}

ui <- navbarPage(
  title = "식단 플래너",
  theme = bslib::bs_theme(bootswatch = "flatly"),
  header = tagList(
    tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://cdn.jsdelivr.net/npm/fullcalendar@6.1.11/index.global.min.css"
      ),
      tags$script(src = "https://cdn.jsdelivr.net/npm/fullcalendar@6.1.11/index.global.min.js"),
      tags$style(HTML(
        "body { background: linear-gradient(180deg, #f6f3ee 0%, #ffffff 60%); }\n",
        ".planner-shell { padding: 16px; }\n",
        ".sidebar-panel { background: #ffffff; border: 1px solid #e2e2e2; border-radius: 12px; padding: 12px; }\n",
        ".recipe-card { background: #f9f5f0; border: 1px solid #e0d7ce; border-radius: 10px; padding: 10px; margin-bottom: 8px; cursor: grab; }\n",
        ".recipe-card:active { cursor: grabbing; }\n",
        ".recipe-title { font-weight: 600; }\n",
        ".recipe-meta { font-size: 12px; color: #6c5f56; }\n",
        "#recipe-card-container { max-height: 420px; overflow-y: auto; padding-right: 4px; }\n",
        ".calendar-wrapper { background: #ffffff; border-radius: 12px; padding: 8px; border: 1px solid #e2e2e2; }\n",
        ".analysis-panel { background: #ffffff; border-radius: 12px; padding: 16px; border: 1px solid #e2e2e2; margin-top: 16px; }\n",
        ".range-note { color: #6c5f56; margin-bottom: 8px; }\n",
        "#meal-calendar { min-height: 620px; }\n"
      )),
      tags$script(HTML(
        "document.addEventListener('DOMContentLoaded', function() {\n",
        "  const calendarEl = document.getElementById('meal-calendar');\n",
        "  if (!calendarEl || !window.FullCalendar) { return; }\n",
        "  const defaultMeal = { meal_slots: 'lunch_dinner', meal_label: '점심|저녁', meal_multiplier: 2 };\n",
        "  function buildDraggable() {\n",
        "    const containerEl = document.getElementById('recipe-card-container');\n",
        "    if (!containerEl) { return; }\n",
        "    if (containerEl.dataset.draggableReady === '1') { return; }\n",
        "    containerEl.dataset.draggableReady = '1';\n",
        "    new FullCalendar.Draggable(containerEl, {\n",
        "      itemSelector: '.recipe-card',\n",
        "      eventData: function(eventEl) {\n",
        "        const title = eventEl.getAttribute('data-title') || 'Meal';\n",
        "        const recipeId = eventEl.getAttribute('data-recipe-id') || '';\n",
        "        return {\n",
        "          id: 'evt-' + Date.now() + '-' + Math.floor(Math.random() * 100000),\n",
        "          title: title,\n",
        "          allDay: true,\n",
        "          extendedProps: {\n",
        "            recipe_id: recipeId,\n",
        "            recipe_name: title,\n",
        "            meal_slots: defaultMeal.meal_slots,\n",
        "            meal_label: defaultMeal.meal_label,\n",
        "            meal_multiplier: defaultMeal.meal_multiplier\n",
        "          }\n",
        "        };\n",
        "      }\n",
        "    });\n",
        "  }\n",
        "  buildDraggable();\n",
        "  const calendar = new FullCalendar.Calendar(calendarEl, {\n",
        "    initialView: 'dayGridMonth',\n",
        "    height: 'auto',\n",
        "    editable: true,\n",
        "    eventStartEditable: true,\n",
        "    eventDurationEditable: true,\n",
        "    eventResizableFromStart: true,\n",
        "    droppable: true,\n",
        "    selectable: true,\n",
        "    dayMaxEvents: true,\n",
        "    headerToolbar: { left: 'prev,next today', center: 'title', right: '' },\n",
        "    eventReceive: function(info) { sendEvent('calendar_event_add', info.event); },\n",
        "    eventDrop: function(info) { sendEvent('calendar_event_change', info.event); },\n",
        "    eventResize: function(info) { sendEvent('calendar_event_change', info.event); },\n",
        "    eventClick: function(info) {\n",
        "      Shiny.setInputValue('calendar_event_click', { id: info.event.id }, { priority: 'event' });\n",
        "    },\n",
        "    select: function(selectionInfo) {\n",
        "      Shiny.setInputValue('calendar_range', {\n",
        "        start: selectionInfo.startStr,\n",
        "        end: selectionInfo.endStr\n",
        "      }, { priority: 'event' });\n",
        "    },\n",
        "    dateClick: function(info) {\n",
        "      const startStr = info.dateStr;\n",
        "      const endDate = new Date(info.date);\n",
        "      endDate.setDate(endDate.getDate() + 1);\n",
        "      const endStr = endDate.toISOString().slice(0, 10);\n",
        "      calendar.select(startStr, endStr);\n",
        "      Shiny.setInputValue('calendar_range', {\n",
        "        start: startStr,\n",
        "        end: endStr\n",
        "      }, { priority: 'event' });\n",
        "    }\n",
        "  });\n",
        "  calendar.render();\n",
        "  function sendEvent(inputId, eventObj) {\n",
        "    const props = eventObj.extendedProps || {};\n",
        "    const recipeName = props.recipe_name || eventObj.title || '';\n",
        "    const mealSlots = props.meal_slots || null;\n",
        "    const mealLabel = props.meal_label || null;\n",
        "    const mealMultiplier = props.meal_multiplier || null;\n",
        "    Shiny.setInputValue(inputId, {\n",
        "      id: eventObj.id,\n",
        "      title: eventObj.title,\n",
        "      recipe_name: recipeName,\n",
        "      start: eventObj.startStr,\n",
        "      end: eventObj.endStr || null,\n",
        "      recipe_id: props.recipe_id || null,\n",
        "      meal_slots: mealSlots,\n",
        "      meal_label: mealLabel,\n",
        "      meal_multiplier: mealMultiplier\n",
        "    }, { priority: 'event' });\n",
        "  }\n",
        "  Shiny.addCustomMessageHandler('calendar_events', function(message) {\n",
        "    calendar.removeAllEvents();\n",
        "    if (!message) { return; }\n",
        "    message.forEach(function(evt) { calendar.addEvent(evt); });\n",
        "  });\n",
        "  Shiny.addCustomMessageHandler('calendar_goto', function(message) {\n",
        "    if (message && message.date) { calendar.gotoDate(message.date); }\n",
        "  });\n",
        "  Shiny.addCustomMessageHandler('calendar_clear_selection', function(message) {\n",
        "    calendar.unselect();\n",
        "  });\n",
        "  const observer = new MutationObserver(function() { buildDraggable(); });\n",
        "  observer.observe(document.body, { childList: true, subtree: true });\n",
        "});\n"
      ))
    )
  ),
  tabPanel(
    "캘린더(Planner)",
    div(
      class = "planner-shell",
      fluidRow(
        column(
          3,
          div(
            class = "sidebar-panel",
            h4("레시피 검색"),
            textInput("recipe_search", NULL, placeholder = "레시피 이름"),
            tags$details(
              open = FALSE,
              tags$summary("고급 검색"),
              selectInput("recipe_category1", "재료 카테고리", choices = c("전체")),
              selectInput("recipe_category2", "요리 스타일", choices = c("전체"))
            ),
            div(id = "recipe-card-container", uiOutput("recipe_cards")),
            tags$hr(),
            h4("대상 선택"),
            selectInput("target_member", "구성원", choices = NULL),
            radioButtons(
              "family_mode",
              "대상 모드",
              choices = c("개인" = "individual", "가족 평균" = "family_avg", "가족 합산" = "family_sum"),
              selected = "individual"
            ),
            tags$small("가족 모드에서는 구성원 선택을 무시합니다."),
            tags$hr(),
            tags$p("캘린더에서 날짜 범위를 드래그하면 분석 범위가 바뀝니다."),
            tags$p("이벤트를 클릭하면 삭제됩니다."),
            checkboxInput("debug_mode", "디버그 표시", value = FALSE),
            tags$hr(),
            h5("내보내기/가져오기"),
            downloadButton("download_events_xlsx", "식단 XLSX 저장"),
            fileInput(
              "upload_events_xlsx",
              "식단 XLSX 불러오기",
              accept = c(".xlsx")
            ),
            actionButton("load_events_xlsx", "불러오기 실행"),
            downloadButton("download_events_overwrite", "덮어쓰기 저장"),
            tags$small("덮어쓰기는 브라우저 제한으로 동일 파일명 재다운로드 방식입니다.")
          )
        ),
        column(
          9,
          div(class = "calendar-wrapper", div(id = "meal-calendar"))
        )
      ),
      div(
        class = "analysis-panel",
        h4("선택 범위 영양 평균 vs 권장량"),
        div(class = "range-note", textOutput("selected_range")),
        plotOutput("nutrition_plot", height = "320px"),
        DTOutput("nutrition_table"),
        conditionalPanel(
          condition = "input.debug_mode == true",
          tags$hr(),
          h5("디버그 정보"),
          verbatimTextOutput("debug_text")
        )
      )
    )
  ),
  tabPanel(
    "가족(Family)",
    fluidPage(
      fluidRow(
        column(
          4,
          div(
            class = "sidebar-panel",
            h4("구성원 추가/수정"),
            textInput("member_name", "이름"),
            selectInput("member_sex", "성별", choices = c("male", "female")),
            numericInput("member_age", "나이", value = 30, min = 0, max = 120),
            numericInput("member_height", "키 (cm)", value = 170, min = 0),
            numericInput("member_weight", "몸무게 (kg)", value = 65, min = 0),
            selectizeInput("member_diseases", "질병", choices = NULL, multiple = TRUE),
            selectInput(
              "member_activity",
              "활동 수준",
              choices = c("sedentary", "light", "moderate", "active"),
              selected = "sedentary"
            ),
            actionButton("add_member", "추가"),
            actionButton("update_member", "수정"),
            actionButton("delete_member", "삭제"),
            tags$hr(),
            actionButton("save_family", "CSV 저장"),
            actionButton("load_family", "CSV 불러오기"),
            tags$small("data/family_members.csv로 저장됩니다.")
          )
        ),
        column(
          8,
          h4("가족 구성원 목록"),
          DTOutput("family_table"),
          h4("권장량 계산 결과"),
          DTOutput("member_reco_table")
        )
      )
    )
  ),
  tabPanel(
    "재료 집계(월별)",
    fluidPage(
      fluidRow(
        column(
          4,
          div(
            class = "sidebar-panel",
            h4("월 선택"),
            dateInput("summary_month", "월", value = as.Date(format(Sys.Date(), "%Y-%m-01")), format = "yyyy-mm-dd"),
            downloadButton("download_ingredients_xlsx", "XLSX로 다른 이름 저장")
          )
        ),
        column(
          8,
          h4("재료 사용량 집계"),
          DTOutput("ingredients_summary_table")
        )
      )
    )
  ),
  tabPanel(
    "레시피 DB",
    fluidPage(
      fluidRow(
        column(
          4,
          div(
            class = "sidebar-panel",
            h4("DB 파일 관리"),
            fileInput("db_file", "DB 파일 업로드", accept = c(".json", ".xml")),
            actionButton("db_load", "로드"),
            textOutput("db_status"),
            downloadButton("db_download", "DB 저장"),
            tags$hr(),
            textInput("db_search", "레시피 검색"),
            selectInput("db_select", "레시피 선택", choices = character())
          )
        ),
        column(
          8,
          h4("레시피 편집"),
          textInput("db_recipe_name", "요리명"),
          textInput("db_cooking_method", "조리법"),
          numericInput("db_serving_size", "1인분 기준", value = 1, min = 1),
          textAreaInput("db_instructions", "조리법", value = "", rows = 4),
          h5("재료 목록"),
          DTOutput("db_ingredients"),
          actionButton("db_add_ingredient", "재료 행 추가"),
          actionButton("db_remove_ingredient", "재료 행 삭제"),
          actionButton("db_save_ingredients_csv", "저장(재료→CSV)"),
          tags$hr(),
          actionButton("db_save_recipe", "저장/업데이트"),
          actionButton("db_delete_recipe", "삭제")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  ingredients <- load_ingredients()
  disease_rules <- load_disease_rules()
  cooking_loss <- load_cooking_loss()
  recipes <- load_recipes(ingredients)

  nutrient_meta <- build_nutrient_meta(ingredients)
  default_recommended <- build_default_recommended(nutrient_meta)
  recipe_nutrition <- tryCatch(
    calculate_recipe_nutrition(recipes, ingredients, nutrient_meta, cooking_loss),
    error = function(e) {
      message("recipe nutrition calculation failed: ", e$message)
      empty_recipe_nutrition(nutrient_meta$nutrient_key)
    }
  )
  recipe_nutrition_raw <- tryCatch(
    calculate_recipe_nutrition(recipes, ingredients, nutrient_meta, NULL),
    error = function(e) {
      message("recipe nutrition raw calculation failed: ", e$message)
      empty_recipe_nutrition(nutrient_meta$nutrient_key)
    }
  )
  recipe_method_lookup <- recipes %>%
    group_by(recipe_id) %>%
    summarize(cooking_method = dplyr::first(cooking_method), .groups = "drop")
  recipes_long_db <- reactiveVal(load_recipes_long_db(ingredients, recipes))
  recipe_meta <- recipes %>%
    group_by(recipe_id, recipe_name) %>%
    summarize(
      cooking_method = dplyr::first(cooking_method),
      category1 = dplyr::first(category1),
      category2 = dplyr::first(category2),
      .groups = "drop"
    ) %>%
    mutate(
      category1 = ifelse(is.na(category1) | category1 == "", "미분류", category1),
      category2 = ifelse(is.na(category2) | category2 == "", "미분류", category2)
    )

  recipe_index_base <- recipe_meta %>%
    left_join(
      recipe_nutrition %>% select(recipe_id, kcal),
      by = "recipe_id"
    )

  rv <- reactiveValues(
    events = tibble::tibble(
      event_id = character(),
      recipe_id = character(),
      recipe_name = character(),
      start_date = as.Date(character()),
      end_date = as.Date(character()),
      cooking_method = character(),
      notes = character(),
      meal_slots = character(),
      meal_label = character(),
      meal_multiplier = numeric()
    ),
    family = empty_family_table(),
    events_xlsx_name = NULL
  )

  rv_db <- reactiveValues(
    db = empty_recipe_db(),
    format = "json",
    filename = NULL,
    ingredients = tibble::tibble(ingredient_id = character(), ingredient_name = character(), amount_g = numeric())
  )

  db_status <- reactiveVal("")
  active_event_id <- reactiveVal(NULL)

  local({
    msg <- ensure_mock_recipe_db(file.path(DATA_DIR, "recipes_db.json"))
    if (msg != "") {
      db_status(msg)
    }
  })

  local({
    json_path <- file.path(DATA_DIR, "recipes_db.json")
    xml_path <- file.path(DATA_DIR, "recipes_db.xml")
    if (file.exists(json_path) && requireNamespace("jsonlite", quietly = TRUE)) {
      rv_db$db <- tryCatch(
        load_recipe_db_json(json_path),
        error = function(e) {
          message("recipes_db.json load failed: ", e$message)
          db_status("레시피 DB 로딩 실패")
          empty_recipe_db()
        }
      )
      rv_db$format <- "json"
      rv_db$filename <- basename(json_path)
    } else if (file.exists(xml_path) && requireNamespace("xml2", quietly = TRUE)) {
      rv_db$db <- tryCatch(
        load_recipe_db_xml(xml_path),
        error = function(e) {
          message("recipes_db.xml load failed: ", e$message)
          db_status("레시피 DB 로딩 실패")
          empty_recipe_db()
        }
      )
      rv_db$format <- "xml"
      rv_db$filename <- basename(xml_path)
    }
  })

  output$db_status <- renderText({
    db_status()
  })

  updateSelectizeInput(
    session,
    "member_diseases",
    choices = sort(unique(disease_rules$disease_code))
  )

  observe({
    members <- rv$family
    choices <- if (nrow(members) == 0) character() else setNames(members$member_id, members$name)
    updateSelectInput(session, "target_member", choices = choices)
  })

  observe({
    categories1 <- recipes %>% pull(category1)
    categories2 <- recipes %>% pull(category2)
    categories1 <- categories1[!is.na(categories1) & categories1 != ""]
    categories2 <- categories2[!is.na(categories2) & categories2 != ""]
    if (length(categories1) == 0) {
      categories1 <- "미분류"
    }
    if (length(categories2) == 0) {
      categories2 <- "미분류"
    }
    choices1 <- c("전체", sort(unique(categories1)))
    choices2 <- c("전체", sort(unique(categories2)))
    updateSelectInput(session, "recipe_category1", choices = choices1, selected = "전체")
    updateSelectInput(session, "recipe_category2", choices = choices2, selected = "전체")
  })

  db_filtered <- reactive({
    db_tbl <- rv_db$db
    if (nrow(db_tbl) == 0) {
      return(db_tbl)
    }
    search <- input$db_search
    if (is.null(search) || length(search) == 0 || is.na(search) || search == "") {
      return(db_tbl)
    }
    search <- normalize_text(search)
    db_tbl %>%
      mutate(search_name = normalize_text(recipe_name)) %>%
      filter(str_detect(search_name, fixed(search))) %>%
      select(-search_name)
  })

  observe({
    db_tbl <- db_filtered()
    choices <- if (nrow(db_tbl) == 0) character() else setNames(db_tbl$recipe_name, db_tbl$recipe_name)
    updateSelectInput(session, "db_select", choices = choices)
  })

  observeEvent(input$db_select, {
    db_tbl <- rv_db$db
    if (nrow(db_tbl) == 0 || is.null(input$db_select) || input$db_select == "") {
      rv_db$ingredients <- default_no_ingredient_row()
      return()
    }
    selected <- db_tbl %>% filter(recipe_name == input$db_select) %>% slice_head(n = 1)
    if (nrow(selected) == 0) {
      rv_db$ingredients <- default_no_ingredient_row()
      return()
    }
    updateTextInput(session, "db_recipe_name", value = selected$recipe_name[1])
    updateTextInput(session, "db_cooking_method", value = selected$cooking_method[1])
    updateNumericInput(session, "db_serving_size", value = selected$serving_size[1])
    updateTextAreaInput(session, "db_instructions", value = selected$instructions[1])
    ingredient_tbl <- selected$ingredients[[1]]
    if (db_has_ingredients(ingredient_tbl)) {
      rv_db$ingredients <- prepare_db_ingredients_display(ingredient_tbl, ingredients)
      return()
    }
    target_name <- normalize_text(selected$recipe_name[1])
    csv_tbl <- recipes_long_db() %>%
      mutate(recipe_name_norm = normalize_text(recipe_name)) %>%
      filter(recipe_name_norm == target_name) %>%
      select(ingredient_id, ingredient_name, amount_g)
    if (nrow(csv_tbl) > 0) {
      rv_db$ingredients <- prepare_db_ingredients_display(csv_tbl, ingredients)
    } else {
      rv_db$ingredients <- default_no_ingredient_row()
    }
  })

  output$recipe_cards <- renderUI({
    tryCatch({
      search <- input$recipe_search
      if (is.null(search) || length(search) == 0 || is.na(search)) {
        search <- ""
      }
      search <- normalize_text(search)
      recipes_index <- recipe_index_base
      if (nrow(recipes_index) == 0) {
        return(tags$div("레시피 데이터가 없습니다."))
      }
      if (search != "") {
        recipes_index <- recipes_index %>%
          mutate(search_name = normalize_text(recipe_name)) %>%
          filter(str_detect(search_name, fixed(search))) %>%
          select(-search_name)
      }

      cat1 <- input$recipe_category1
      cat2 <- input$recipe_category2
      if (!is.null(cat1) && cat1 != "" && cat1 != "전체") {
        recipes_index <- recipes_index %>% filter(category1 == cat1)
      }
      if (!is.null(cat2) && cat2 != "" && cat2 != "전체") {
        recipes_index <- recipes_index %>% filter(category2 == cat2)
      }

      recipes_index <- recipes_index %>% slice_head(n = 200)
      if (nrow(recipes_index) == 0) {
        return(tags$div("검색 결과가 없습니다."))
      }

      tagList(lapply(seq_len(nrow(recipes_index)), function(i) {
        row <- recipes_index[i, ]
        kcal <- ifelse(is.na(row$kcal), "-", round(row$kcal))
        method_label <- ifelse(is.na(row$cooking_method) || row$cooking_method == "", "raw", row$cooking_method)
        category_label <- paste0(row$category1, " · ", row$category2)
        tags$div(
          class = "recipe-card",
          `data-title` = row$recipe_name,
          `data-recipe-id` = row$recipe_id,
          tags$div(class = "recipe-title", row$recipe_name),
          tags$div(class = "recipe-meta", category_label),
          tags$div(class = "recipe-meta", paste0(kcal, " kcal / 1인분")),
          tags$div(class = "recipe-meta", paste0("조리법: ", method_label))
        )
      }))
    }, error = function(e) {
      tags$div(paste("레시피 카드 로드 실패:", e$message))
    })
  })

  observeEvent(input$calendar_event_add, {
    payload <- input$calendar_event_add
    new_row <- parse_event_payload(payload)
    if (is.null(new_row)) {
      return()
    }
    new_row <- coerce_event_types(new_row)
    method_row <- recipe_method_lookup %>% filter(recipe_id == new_row$recipe_id) %>% slice_head(n = 1)
    method_val <- if (nrow(method_row) == 0) "raw" else method_row$cooking_method[1]
    new_row$cooking_method <- ifelse(is.na(method_val) || method_val == "", "raw", method_val)
    new_row$notes <- NA_character_
    new_row <- normalize_event_meal_fields(new_row)
    rv$events <- bind_rows(rv$events, new_row) %>% distinct(event_id, .keep_all = TRUE)
  })

  observeEvent(input$calendar_event_change, {
    payload <- input$calendar_event_change
    updated <- rv$events %>% coerce_event_types() %>% normalize_event_meal_fields()
    new_row <- parse_event_payload(payload)
    if (is.null(new_row)) {
      return()
    }
    new_row <- coerce_event_types(new_row)
    idx <- match(new_row$event_id, updated$event_id)
    if (is.na(idx)) {
      method_row <- recipe_method_lookup %>% filter(recipe_id == new_row$recipe_id) %>% slice_head(n = 1)
      method_val <- if (nrow(method_row) == 0) "raw" else method_row$cooking_method[1]
      new_row$cooking_method <- ifelse(is.na(method_val) || method_val == "", "raw", method_val)
      new_row$notes <- NA_character_
      new_row <- normalize_event_meal_fields(new_row)
      updated <- bind_rows(updated, new_row)
    } else {
      new_row$cooking_method <- updated$cooking_method[idx]
      new_row$notes <- updated$notes[idx]
      if (is.na(new_row$meal_slots) || new_row$meal_slots == "") {
        new_row$meal_slots <- updated$meal_slots[idx]
      }
      new_row <- normalize_event_meal_fields(new_row)
      updated$recipe_id[idx] <- as.character(new_row$recipe_id)
      updated$recipe_name[idx] <- as.character(new_row$recipe_name)
      updated$start_date[idx] <- as.Date(new_row$start_date)
      updated$end_date[idx] <- as.Date(new_row$end_date)
      updated$meal_slots[idx] <- as.character(new_row$meal_slots)
      updated$meal_label[idx] <- as.character(new_row$meal_label)
      updated$meal_multiplier[idx] <- suppressWarnings(as.numeric(new_row$meal_multiplier))
    }
    rv$events <- updated
  })

  observeEvent(input$calendar_event_remove, {
    payload <- input$calendar_event_remove
    if (is.null(payload$id)) {
      return()
    }
    rv$events <- rv$events %>% filter(event_id != as.character(payload$id))
  })

  observeEvent(input$calendar_event_click, {
    payload <- input$calendar_event_click
    if (is.null(payload$id)) {
      return()
    }
    events <- normalize_event_meal_fields(rv$events)
    idx <- match(as.character(payload$id), events$event_id)
    if (is.na(idx)) {
      return()
    }
    rv$events <- events
    active_event_id(events$event_id[idx])
    current <- events[idx, ]
    showModal(modalDialog(
      title = paste0("끼니 설정: ", current$recipe_name),
      radioButtons("meal_choice", "끼니 조합", choices = MEAL_SLOT_CHOICES, selected = current$meal_slots),
      easyClose = TRUE,
      footer = tagList(
        actionButton("meal_apply", "적용"),
        actionButton("meal_duplicate_breakfast", "복제하여 아침 추가"),
        actionButton("meal_delete", "삭제"),
        modalButton("취소")
      )
    ))
  })

  observeEvent(input$meal_apply, {
    event_id <- active_event_id()
    if (is.null(event_id) || is.na(event_id) || event_id == "") {
      return()
    }
    events <- normalize_event_meal_fields(rv$events)
    idx <- match(event_id, events$event_id)
    if (is.na(idx)) {
      return()
    }
    events$meal_slots[idx] <- input$meal_choice
    events <- normalize_event_meal_fields(events)
    rv$events <- events
    removeModal()
    active_event_id(NULL)
  })

  observeEvent(input$meal_duplicate_breakfast, {
    event_id <- active_event_id()
    if (is.null(event_id) || is.na(event_id) || event_id == "") {
      return()
    }
    events <- normalize_event_meal_fields(rv$events)
    idx <- match(event_id, events$event_id)
    if (is.na(idx)) {
      return()
    }
    new_row <- events[idx, ]
    new_row$event_id <- generate_event_id()
    new_row$meal_slots <- "breakfast"
    new_row <- normalize_event_meal_fields(new_row)
    rv$events <- bind_rows(events, new_row)
    removeModal()
    active_event_id(NULL)
  })

  observeEvent(input$meal_delete, {
    target_id <- active_event_id()
    if (is.null(target_id) || is.na(target_id) || target_id == "") {
      return()
    }
    rv$events <- rv$events %>% filter(event_id != target_id)
    removeModal()
    active_event_id(NULL)
  })

  observe({
    events <- rv$events %>% coerce_event_types() %>% normalize_event_meal_fields()
    if (nrow(events) == 0) {
      session$sendCustomMessage("calendar_events", list())
      return()
    }
    event_list <- lapply(seq_len(nrow(events)), function(i) {
      row <- events[i, ]
      end_exclusive <- as.Date(row$end_date) + 1
      meal_color <- meal_color_for_slots(row$meal_slots)
      list(
        id = row$event_id,
        title = format_event_title(row$recipe_name, row$meal_label, row$meal_multiplier),
        start = format(as.Date(row$start_date), "%Y-%m-%d"),
        end = format(end_exclusive, "%Y-%m-%d"),
        allDay = TRUE,
        backgroundColor = meal_color,
        borderColor = meal_color,
        extendedProps = list(
          recipe_id = row$recipe_id,
          recipe_name = row$recipe_name,
          meal_slots = row$meal_slots,
          meal_label = row$meal_label,
          meal_multiplier = row$meal_multiplier
        )
      )
    })
    session$sendCustomMessage("calendar_events", event_list)
  })

  selected_range <- reactive({
    parse_calendar_range(input$calendar_range)
  })

  output$selected_range <- renderText({
    range <- selected_range()
    days <- as.integer(difftime(range$end, range$start, units = "days")) + 1
    paste0(
      format(range$start, "%Y-%m-%d"),
      " ~ ",
      format(range$end, "%Y-%m-%d"),
      " (", days, "일 평균)"
    )
  })

  member_baseline <- reactive({
    members <- rv$family
    if (nrow(members) == 0) {
      return(tibble::tibble())
    }
    bind_rows(lapply(seq_len(nrow(members)), function(i) {
      member <- members[i, ]
      calculate_baseline(member) %>%
        mutate(member_id = member$member_id, name = member$name)
    }))
  })

  member_adjusted <- reactive({
    members <- rv$family
    baseline <- member_baseline()
    if (nrow(baseline) == 0 || nrow(members) == 0) {
      return(tibble::tibble())
    }
    bind_rows(lapply(seq_len(nrow(members)), function(i) {
      member <- members[i, ]
      base_member <- baseline %>% filter(member_id == member$member_id)
      diseases <- parse_diseases(member$diseases)
      adjusted <- apply_disease_rules(base_member, diseases, disease_rules)
      adjusted %>% mutate(member_id = member$member_id, name = member$name)
    }))
  })

  target_recommended <- reactive({
    members <- rv$family
    adjusted <- member_adjusted()
    mode <- input$family_mode

    if (nrow(members) == 0 || nrow(adjusted) == 0) {
      return(default_recommended)
    }

    if (mode == "individual") {
      member_id_sel <- input$target_member
      if (is.null(member_id_sel) || !member_id_sel %in% adjusted$member_id) {
        return(default_recommended)
      }
      return(
        adjusted %>%
          filter(member_id == member_id_sel) %>%
          select(nutrient_key, value = adjusted_value)
      )
    }

    aggregate_fun <- if (mode == "family_sum") sum else mean
    adjusted %>%
      group_by(nutrient_key) %>%
      summarize(value = aggregate_fun(adjusted_value, na.rm = TRUE), .groups = "drop") %>%
      right_join(nutrient_meta %>% select(nutrient_key), by = "nutrient_key")
  })

  actual_avg_tbl <- reactive({
    range <- selected_range()
    calculate_intake_average(
      rv$events,
      recipe_nutrition_raw,
      cooking_loss,
      recipe_method_lookup,
      range$start,
      range$end,
      nutrient_meta$nutrient_key
    )
  })

  nutrition_compare <- reactive({
    actual_avg <- actual_avg_tbl()
    recommended <- target_recommended()

    nutrient_meta %>%
      select(nutrient_key, label, unit, order) %>%
      left_join(actual_avg, by = "nutrient_key") %>%
      left_join(recommended, by = "nutrient_key") %>%
      mutate(
        actual_avg = replace_na(actual_avg, 0),
        recommended = ifelse(is.na(value) | value <= 0, NA_real_, value),
        pct = ifelse(is.na(recommended), NA_real_, (actual_avg / recommended) * 100),
        pct_plot = ifelse(is.na(pct), 0, pct),
        recommended_label = ifelse(
          is.na(recommended),
          "권장 N/A",
          paste0("권장 ", format_amount(recommended, unit))
        ),
        actual_label = paste0("섭취 ", format_amount(actual_avg, unit))
      ) %>%
      arrange(order)
  })

  output$nutrition_plot <- renderPlot({
    tryCatch({
      range <- selected_range()
      validate(need(!is.null(range$start) && !is.null(range$end), "선택된 기간이 없습니다."))
      event_count <- nrow(events_in_range(rv$events, range$start, range$end))
      if (event_count == 0) {
        plot.new()
        text(0.1, 0.5, "선택된 기간에 이벤트가 없습니다.")
        return(invisible(NULL))
      }

      plot_tbl <- nutrition_compare()
      if (nrow(plot_tbl) == 0) {
        plot.new()
        text(0.1, 0.5, "표시할 데이터가 없습니다.")
        return(invisible(NULL))
      }
      if (all(is.na(plot_tbl$recommended) | plot_tbl$recommended <= 0)) {
        plot.new()
        text(0.1, 0.5, "권장량 데이터가 없습니다.")
        return(invisible(NULL))
      }

      plot_tbl <- plot_tbl %>%
        mutate(label = factor(label, levels = rev(label)))

      x_max <- max(200, max(plot_tbl$pct_plot, na.rm = TRUE))
      x_right <- x_max + 15

      ggplot(plot_tbl, aes(y = label, x = pct_plot)) +
        geom_col(fill = "#000000", width = 0.6) +
        geom_vline(xintercept = 100, linetype = "dashed", color = "#b07d62") +
        geom_text(aes(label = recommended_label), x = 2, hjust = 0, size = 3.1, color = "#ffffff") +
        geom_text(aes(label = actual_label), x = x_right, hjust = 1, size = 3.1, color = "#2b2b2b") +
        scale_x_continuous(
          limits = c(0, x_right + 5),
          labels = function(x) paste0(x, "%"),
          expand = c(0, 0)
        ) +
        labs(x = "권장량 대비 (%)", y = NULL) +
        coord_cartesian(clip = "off") +
        theme_minimal(base_size = 12) +
        theme(
          panel.grid.major.y = element_blank(),
          plot.margin = margin(5.5, 80, 5.5, 10)
        )
    }, error = function(e) {
      plot.new()
      text(0.1, 0.5, e$message)
    })
  })

  output$nutrition_table <- renderDT({
    tryCatch({
      range <- selected_range()
      event_count <- nrow(events_in_range(rv$events, range$start, range$end))
      if (event_count == 0) {
        return(datatable(
          tibble::tibble(안내 = "선택된 기간에 이벤트가 없습니다."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }

      tbl <- nutrition_compare()
      if (nrow(tbl) == 0) {
        return(datatable(
          tibble::tibble(안내 = "표시할 데이터가 없습니다."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }
      if (all(is.na(tbl$recommended) | tbl$recommended <= 0)) {
        return(datatable(
          tibble::tibble(안내 = "권장량 데이터가 없습니다."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }

      tbl <- tbl %>%
        mutate(
          unit = ifelse(is.na(unit) | unit == "", "단위 미정", unit),
          actual_avg = round(actual_avg, 1),
          recommended_value = ifelse(is.na(recommended), NA_real_, round(recommended, 1)),
          actual_label = paste0(actual_avg, " ", unit),
          recommended_label = ifelse(
            is.na(recommended_value),
            "N/A",
            paste0(recommended_value, " ", unit)
          ),
          pct = ifelse(is.na(pct), "N/A", paste0(round(pct, 1), "%"))
        ) %>%
        arrange(order) %>%
        select(영양소 = label, `평균 섭취` = actual_label, `권장량` = recommended_label, `권장량 대비` = pct)

      datatable(tbl, rownames = FALSE, options = list(pageLength = 15))
    }, error = function(e) {
      datatable(
        tibble::tibble(오류 = e$message),
        rownames = FALSE,
        options = list(dom = "t")
      )
    })
  })

  output$debug_text <- renderText({
    if (!isTRUE(input$debug_mode)) {
      return("")
    }
    range <- selected_range()
    actual_avg <- actual_avg_tbl()
    actual_raw <- calculate_intake_average(
      rv$events,
      recipe_nutrition_raw,
      tibble::tibble(),
      recipe_method_lookup,
      range$start,
      range$end,
      nutrient_meta$nutrient_key
    )
    recommended_adj <- target_recommended()
    events_in_scope <- events_in_range(rv$events, range$start, range$end)
    events_in_scope <- normalize_event_meal_fields(events_in_scope)
    event_ids <- events_in_scope$event_id

    text_blocks <- c(
      paste0("recipes 로드 행 수: ", nrow(recipes)),
      paste0("recipe_index_base 행 수: ", nrow(recipe_index_base)),
      paste0("family 로드 행 수: ", nrow(rv$family)),
      paste0("cooking_loss 로드 행 수: ", nrow(cooking_loss)),
      paste0("선택 범위: ", format(range$start, "%Y-%m-%d"), " ~ ", format(range$end, "%Y-%m-%d")),
      paste0("이벤트 수: ", length(event_ids)),
      paste0("이벤트 ID: ", ifelse(length(event_ids) == 0, "없음", paste(event_ids, collapse = ", "))),
      "끼니 요약:",
      capture.output(utils::head(events_in_scope %>% select(event_id, meal_label, meal_multiplier))),
      "actual_raw 구조:",
      capture.output(str(actual_raw)),
      "actual_raw head:",
      capture.output(utils::head(actual_raw)),
      "actual_avg 구조:",
      capture.output(str(actual_avg)),
      "actual_avg head:",
      capture.output(utils::head(actual_avg)),
      "recommended_adj 구조:",
      capture.output(str(recommended_adj)),
      "recommended_adj head:",
      capture.output(utils::head(recommended_adj))
    )
    paste(text_blocks, collapse = "\n")
  })

  output$family_table <- renderDT({
    members <- rv$family
    if (nrow(members) == 0) {
      members <- empty_family_table()
    }
    bmi_vals <- mapply(calculate_bmi, members$weight_kg, members$height_cm)
    bmi_class <- vapply(bmi_vals, classify_bmi, character(1))
    members <- members %>%
      mutate(
        BMI = ifelse(is.na(bmi_vals), NA_real_, round(bmi_vals, 1)),
        `비만도` = bmi_class
      ) %>%
      select(
        member_id, name, sex, age, height_cm, weight_kg, BMI, `비만도`,
        diseases, activity_level
      )
    datatable(
      members,
      rownames = FALSE,
      selection = "single",
      options = list(pageLength = 8)
    )
  })

  output$db_ingredients <- renderDT({
    datatable(
      rv_db$ingredients,
      rownames = FALSE,
      editable = TRUE,
      selection = "single",
      options = list(
        dom = "t",
        pageLength = 15,
        columnDefs = list(
          list(visible = FALSE, targets = 0)
        )
      )
    )
  })

  observeEvent(input$db_ingredients_cell_edit, {
    info <- input$db_ingredients_cell_edit
    if (is.null(info) || is.null(info$col) || length(info$col) == 0) {
      return()
    }
    if (is.null(info$row) || length(info$row) == 0) {
      return()
    }
    df <- rv_db$ingredients
    if (nrow(df) == 0) {
      return()
    }
    col_index <- as.integer(info$col) + 1
    row_index <- as.integer(info$row)
    if (is.na(col_index) || is.na(row_index)) {
      return()
    }
    if (col_index < 1 || row_index < 1 || col_index > ncol(df) || row_index > nrow(df)) {
      return()
    }
    col_name <- names(df)[col_index]
    if (length(col_name) == 0) {
      return()
    }
    if (col_name == "amount_g") {
      df[row_index, col_index] <- as.numeric(info$value)
    } else if (col_name == "ingredient_id") {
      df[row_index, col_index] <- as.character(info$value)
    } else if (col_name == "ingredient_name") {
      df[row_index, col_index] <- as.character(info$value)
    } else {
      df[row_index, col_index] <- as.character(info$value)
    }
    rv_db$ingredients <- df
  })

  observeEvent(input$db_add_ingredient, {
    df <- rv_db$ingredients
    if (nrow(df) == 1 && df$ingredient_name[1] == "재료 없음") {
      df <- df[0, , drop = FALSE]
    }
    new_row <- tibble::tibble(ingredient_id = "", ingredient_name = "", amount_g = 0)
    rv_db$ingredients <- bind_rows(df, new_row)
  })

  observeEvent(input$db_remove_ingredient, {
    idx <- input$db_ingredients_rows_selected
    if (length(idx) == 0) {
      return()
    }
    df <- rv_db$ingredients
    rv_db$ingredients <- df[-idx, , drop = FALSE]
  })

  observeEvent(input$db_save_ingredients_csv, {
    recipe_name_val <- input$db_recipe_name
    if (is.null(recipe_name_val) || recipe_name_val == "") {
      recipe_name_val <- input$db_select
    }
    if (is.null(recipe_name_val) || recipe_name_val == "") {
      showNotification("요리명이 비어 있습니다.", type = "warning")
      return()
    }
    active_name <- input$db_select
    if (!is.null(active_name) && active_name != "" && active_name != recipe_name_val) {
      showNotification("현재 선택된 레시피와 요리명이 다릅니다. 선택 후 다시 저장하세요.", type = "warning")
      return()
    }

    ing_tbl <- rv_db$ingredients
    ing_tbl <- ensure_columns(ing_tbl, c("ingredient_id", "ingredient_name", "amount_g"), default_value = NA)
    ing_tbl <- ing_tbl %>%
      mutate(
        ingredient_id = as.character(ingredient_id),
        ingredient_name = as.character(ingredient_name),
        amount_g = as.numeric(amount_g)
      )
    ing_tbl <- ing_tbl %>%
      mutate(
        ingredient_name = ifelse(is.na(ingredient_name) | ingredient_name == "재료 없음", "", ingredient_name)
      ) %>%
      filter(
        !(is.na(ingredient_name) | ingredient_name == "") |
          !(is.na(ingredient_id) | ingredient_id == "")
      )

    name_map <- ingredients %>%
      mutate(name_norm = normalize_text(ingredient_name)) %>%
      group_by(name_norm) %>%
      summarize(ingredient_id = dplyr::first(ingredient_id), .groups = "drop")
    db_ing_tbl <- ing_tbl %>%
      mutate(ingredient_id = ifelse(is.na(ingredient_id) | ingredient_id == "", NA_character_, ingredient_id)) %>%
      mutate(name_norm = normalize_text(ingredient_name)) %>%
      left_join(name_map, by = "name_norm", suffix = c("", "_map")) %>%
      mutate(ingredient_id = coalesce(ingredient_id, ingredient_id_map)) %>%
      select(-any_of(c("name_norm", "ingredient_id_map")))

    if (!dir.exists(DATA_DIR)) {
      dir.create(DATA_DIR, recursive = TRUE)
    }
    path <- file.path(DATA_DIR, "recipes_long.csv")
    file_exists <- file.exists(path)
    existing <- if (file_exists) {
      tryCatch(
        readr::read_csv(path, show_col_types = FALSE),
        error = function(e) {
          showNotification(paste("recipes_long.csv 로드 실패:", e$message), type = "error")
          NULL
        }
      )
    } else {
      tibble::tibble()
    }
    if (is.null(existing)) {
      return()
    }

    if (file_exists) {
      required_cols <- c("recipe_name", "amount_g")
      missing_cols <- setdiff(required_cols, names(existing))
      if (length(missing_cols) > 0) {
        showNotification(
          paste("recipes_long.csv 필수 컬럼 누락:", paste(missing_cols, collapse = ", ")),
          type = "error"
        )
        return()
      }
      target_cols <- names(existing)
    } else {
      target_cols <- c("recipe_name", "ingredient_name", "amount_g")
    }

    use_ingredient_id <- "ingredient_id" %in% target_cols
    use_ingredient_name <- "ingredient_name" %in% target_cols
    if (!use_ingredient_id && !use_ingredient_name) {
      showNotification("recipes_long.csv에 저장할 재료 컬럼이 없습니다.", type = "error")
      return()
    }
    if (!file_exists) {
      existing <- tibble::tibble(
        recipe_name = character(),
        amount_g = numeric(),
        recipe_name_norm = character()
      )
      if ("ingredient_name" %in% target_cols) {
        existing$ingredient_name <- character()
      }
      if ("ingredient_id" %in% target_cols) {
        existing$ingredient_id <- character()
      }
      if ("recipe_id" %in% target_cols) {
        existing$recipe_id <- character()
      }
    } else {
      existing <- existing %>%
        mutate(
          recipe_name = as.character(recipe_name),
          amount_g = as.numeric(amount_g),
          recipe_name_norm = normalize_text(recipe_name)
        )
      if ("ingredient_id" %in% names(existing)) {
        existing$ingredient_id <- as.character(existing$ingredient_id)
      }
      if ("ingredient_name" %in% names(existing)) {
        existing$ingredient_name <- as.character(existing$ingredient_name)
      }
      if ("recipe_id" %in% names(existing)) {
        existing$recipe_id <- as.character(existing$recipe_id)
      }
    }
    target_norm <- normalize_text(recipe_name_val)
    existing_target <- existing %>%
      filter(recipe_name_norm == target_norm)
    existing_kept <- existing %>%
      filter(is.na(recipe_name_norm) | recipe_name_norm != target_norm) %>%
      select(-recipe_name_norm)

    if (length(target_cols) == 0) {
      target_cols <- c("recipe_name", "ingredient_name", "amount_g")
      use_ingredient_id <- FALSE
      use_ingredient_name <- TRUE
    }

    recipe_id_val <- NA_character_
    if ("recipe_id" %in% target_cols) {
      existing_id <- existing_target %>%
        pull(recipe_id)
      existing_id <- existing_id[!is.na(existing_id) & existing_id != ""]
      if (length(existing_id) > 0) {
        recipe_id_val <- as.character(existing_id[1])
      } else if (nrow(recipes) > 0) {
        name_map <- recipes %>%
          distinct(recipe_id, recipe_name) %>%
          mutate(recipe_name_norm = normalize_text(recipe_name))
        match_row <- name_map %>%
          filter(recipe_name_norm == target_norm) %>%
          slice_head(n = 1)
        if (nrow(match_row) > 0) {
          recipe_id_val <- as.character(match_row$recipe_id[1])
        }
      }
    }

    carry_cols <- setdiff(target_cols, c("ingredient_id", "amount_g", "ingredient_name"))
    carry_vals <- list()
    if (nrow(existing_target) > 0) {
      for (col_name in carry_cols) {
        if (col_name == "recipe_name") {
          carry_vals[[col_name]] <- recipe_name_val
        } else if (col_name == "recipe_id") {
          carry_vals[[col_name]] <- recipe_id_val
        } else {
          vals <- existing_target[[col_name]]
          vals <- vals[!is.na(vals) & vals != ""]
          carry_vals[[col_name]] <- if (length(vals) > 0) vals[1] else NA
        }
      }
    } else {
      for (col_name in carry_cols) {
        if (col_name == "recipe_name") {
          carry_vals[[col_name]] <- recipe_name_val
        } else if (col_name == "recipe_id") {
          carry_vals[[col_name]] <- recipe_id_val
        } else {
          carry_vals[[col_name]] <- NA
        }
      }
    }

    if (nrow(ing_tbl) > 0) {
      if (use_ingredient_id) {
        ing_tbl <- ing_tbl %>%
          mutate(ingredient_id = ifelse(is.na(ingredient_id) | ingredient_id == "", NA_character_, ingredient_id)) %>%
          mutate(name_norm = normalize_text(ingredient_name)) %>%
          left_join(name_map, by = "name_norm", suffix = c("", "_map")) %>%
          mutate(ingredient_id = coalesce(ingredient_id, ingredient_id_map)) %>%
          select(-any_of(c("name_norm", "ingredient_id_map")))
      } else {
        ing_tbl <- ing_tbl %>%
          filter(!is.na(ingredient_name) & ingredient_name != "")
      }
    }

    if (nrow(ing_tbl) > 0) {
      new_rows <- ing_tbl %>%
        mutate(recipe_name = recipe_name_val)
      if (use_ingredient_name && "ingredient_name" %in% names(new_rows)) {
        new_rows$ingredient_name <- as.character(new_rows$ingredient_name)
      }
      if (use_ingredient_name && !"ingredient_name" %in% names(new_rows)) {
        new_rows$ingredient_name <- NA_character_
      }
      if ("recipe_id" %in% target_cols) {
        new_rows$recipe_id <- recipe_id_val
      }
      for (col_name in names(carry_vals)) {
        if (!col_name %in% names(new_rows)) {
          new_rows[[col_name]] <- carry_vals[[col_name]]
        } else if (col_name != "recipe_name" && col_name != "recipe_id") {
          new_rows[[col_name]] <- carry_vals[[col_name]]
        }
      }
      new_rows <- ensure_columns(new_rows, target_cols, default_value = NA)
      if ("recipe_id" %in% names(new_rows)) {
        new_rows$recipe_id <- as.character(new_rows$recipe_id)
      }
      if ("ingredient_id" %in% names(new_rows)) {
        new_rows$ingredient_id <- as.character(new_rows$ingredient_id)
      }
      new_rows <- new_rows %>% select(all_of(target_cols))
      updated <- bind_rows(existing_kept, new_rows)
    } else {
      updated <- existing_kept
    }

    tryCatch(
      {
        if (nrow(updated) > 0) {
          readr::write_csv(updated, path)
        } else {
          readr::write_csv(
            tibble::tibble(
              recipe_name = character(),
              ingredient_id = character(),
              amount_g = numeric()
            ),
            path
          )
        }
        recipes_long_db(load_recipes_long_db(ingredients, recipes))
        if (nrow(db_ing_tbl) > 0) {
          db_tbl <- rv_db$db
          idx <- match(recipe_name_val, db_tbl$recipe_name)
          if (!is.na(idx)) {
            db_tbl$ingredients[[idx]] <- db_ing_tbl
            rv_db$db <- db_tbl
          }
          rv_db$ingredients <- prepare_db_ingredients_display(db_ing_tbl, ingredients)
        }
        showNotification("recipes_long.csv 저장 완료", type = "message")
      },
      error = function(e) {
        showNotification(paste("recipes_long.csv 저장 실패:", e$message), type = "error")
      }
    )
  })

  observeEvent(input$family_table_rows_selected, {
    idx <- input$family_table_rows_selected
    members <- rv$family
    if (length(idx) == 0 || nrow(members) == 0) {
      return()
    }
    member <- members[idx, ]
    updateTextInput(session, "member_name", value = member$name)
    updateSelectInput(session, "member_sex", selected = member$sex)
    updateNumericInput(session, "member_age", value = member$age)
    updateNumericInput(session, "member_height", value = member$height_cm)
    updateNumericInput(session, "member_weight", value = member$weight_kg)
    updateSelectInput(session, "member_activity", selected = member$activity_level)
    updateSelectizeInput(
      session,
      "member_diseases",
      selected = parse_diseases(member$diseases)
    )
  })

  observeEvent(input$add_member, {
    members <- rv$family
    next_id <- if (nrow(members) == 0) {
      1
    } else {
      max(as.integer(gsub("[^0-9]", "", members$member_id)), na.rm = TRUE) + 1
    }
    new_member <- tibble::tibble(
      member_id = paste0("M", sprintf("%03d", next_id)),
      name = input$member_name,
      sex = input$member_sex,
      age = input$member_age,
      height_cm = input$member_height,
      weight_kg = input$member_weight,
      diseases = paste(input$member_diseases, collapse = ","),
      activity_level = input$member_activity
    )
    rv$family <- bind_rows(members, new_member)
  })

  observeEvent(input$update_member, {
    idx <- input$family_table_rows_selected
    if (length(idx) == 0) {
      return()
    }
    members <- rv$family
    if (nrow(members) == 0) {
      return()
    }
    members[idx, ] <- tibble::tibble(
      member_id = members$member_id[idx],
      name = input$member_name,
      sex = input$member_sex,
      age = input$member_age,
      height_cm = input$member_height,
      weight_kg = input$member_weight,
      diseases = paste(input$member_diseases, collapse = ","),
      activity_level = input$member_activity
    )
    rv$family <- members
  })

  observeEvent(input$delete_member, {
    idx <- input$family_table_rows_selected
    if (length(idx) == 0) {
      return()
    }
    rv$family <- rv$family[-idx, , drop = FALSE]
  })

  output$member_reco_table <- renderDT({
    members <- rv$family
    if (nrow(members) == 0) {
      return(datatable(tibble::tibble(), options = list(pageLength = 8)))
    }
    idx <- input$family_table_rows_selected
    if (length(idx) == 0) {
      idx <- 1
    }
    member <- members[idx, ]
    baseline <- calculate_baseline(member)
    adjusted <- apply_disease_rules(baseline, parse_diseases(member$diseases), disease_rules)

    tbl <- adjusted %>%
      left_join(baseline %>% rename(baseline = value), by = "nutrient_key") %>%
      right_join(nutrient_meta %>% select(nutrient_key, label, unit, order), by = "nutrient_key") %>%
      mutate(
        unit = ifelse(is.na(unit) | unit == "", "단위 미정", unit),
        baseline = ifelse(is.na(baseline), NA_real_, round(baseline, 1)),
        adjusted = ifelse(is.na(adjusted_value), NA_real_, round(adjusted_value, 1)),
        baseline_label = ifelse(is.na(baseline), "N/A", paste0(baseline, " ", unit)),
        adjusted_label = ifelse(is.na(adjusted), "N/A", paste0(adjusted, " ", unit))
      ) %>%
      arrange(order) %>%
      select(영양소 = label, `기본 권장량` = baseline_label, `보정 권장량` = adjusted_label)

    datatable(tbl, rownames = FALSE, options = list(pageLength = 8))
  })

  output$ingredients_summary_table <- renderDT({
    month_date <- input$summary_month
    if (is.null(month_date) || is.na(month_date)) {
      month_date <- Sys.Date()
    }
    month_start <- as.Date(format(as.Date(month_date), "%Y-%m-01"))
    summary_tbl <- calculate_monthly_ingredient_summary(rv$events, recipes, ingredients, month_start)
    if (nrow(summary_tbl) == 0) {
      summary_tbl <- tibble::tibble(안내 = "선택한 월에 이벤트가 없습니다.")
    } else {
      summary_tbl <- summary_tbl %>%
        mutate(total_amount_g = round(total_amount_g, 1))
    }
    datatable(summary_tbl, rownames = FALSE, options = list(pageLength = 12))
  })

  output$download_ingredients_xlsx <- downloadHandler(
    filename = function() {
      month_date <- input$summary_month
      if (is.null(month_date) || is.na(month_date)) {
        month_date <- Sys.Date()
      }
      sprintf("ingredients_summary_%s.xlsx", format(as.Date(month_date), "%Y%m"))
    },
    content = function(file) {
      if (!requireNamespace("openxlsx", quietly = TRUE)) {
        stop("openxlsx 패키지가 필요합니다.")
      }
      month_date <- input$summary_month
      if (is.null(month_date) || is.na(month_date)) {
        month_date <- Sys.Date()
      }
      month_start <- as.Date(format(as.Date(month_date), "%Y-%m-01"))
      summary_tbl <- calculate_monthly_ingredient_summary(rv$events, recipes, ingredients, month_start)
      openxlsx::write.xlsx(summary_tbl, file, sheetName = "ingredients")
    }
  )

  observeEvent(input$save_family, {
    if (!dir.exists(DATA_DIR)) {
      dir.create(DATA_DIR, recursive = TRUE)
    }
    path <- file.path(DATA_DIR, "family_members.csv")
    readr::write_csv(rv$family, path)
  })

  observeEvent(input$load_family, {
    path <- file.path(DATA_DIR, "family_members.csv")
    if (!file.exists(path)) {
      showNotification("family_members.csv 파일이 없습니다.", type = "warning")
      rv$family <- empty_family_table()
      return()
    }
    loaded <- tryCatch(
      readr::read_csv(path, show_col_types = FALSE),
      error = function(e) {
        showNotification(paste("family_members.csv 로드 실패:", e$message), type = "error")
        empty_family_table()
      }
    )
    if ("height" %in% names(loaded) && !"height_cm" %in% names(loaded)) {
      loaded <- loaded %>% rename(height_cm = height)
    }
    if ("weight" %in% names(loaded) && !"weight_kg" %in% names(loaded)) {
      loaded <- loaded %>% rename(weight_kg = weight)
    }
    if ("activity" %in% names(loaded) && !"activity_level" %in% names(loaded)) {
      loaded <- loaded %>% rename(activity_level = activity)
    }
    if ("disease" %in% names(loaded) && !"diseases" %in% names(loaded)) {
      loaded <- loaded %>% rename(diseases = disease)
    }
    loaded <- ensure_columns(
      loaded,
      c("member_id", "name", "sex", "age", "height_cm", "weight_kg", "diseases", "activity_level"),
      default_value = NA
    )
    if (nrow(loaded) == 0) {
      showNotification("family_members.csv 파일이 비어 있습니다.", type = "warning")
      rv$family <- empty_family_table()
      return()
    }
    rv$family <- loaded %>%
      mutate(
        member_id = as.character(member_id),
        name = as.character(name),
        sex = as.character(sex),
        age = as.numeric(age),
        height_cm = as.numeric(height_cm),
        weight_kg = as.numeric(weight_kg),
        diseases = as.character(diseases),
        activity_level = as.character(activity_level)
      )
  })

  observeEvent(input$db_load, {
    if (is.null(input$db_file)) {
      return()
    }
    file_path <- input$db_file$datapath
    file_name <- input$db_file$name
    ext <- tolower(tools::file_ext(file_name))
    if (ext == "json") {
      if (!requireNamespace("jsonlite", quietly = TRUE)) {
        showNotification("jsonlite 패키지가 필요합니다.", type = "error")
        return()
      }
      rv_db$db <- load_recipe_db_json(file_path)
      rv_db$format <- "json"
    } else if (ext == "xml") {
      if (!requireNamespace("xml2", quietly = TRUE)) {
        showNotification("xml2 패키지가 필요합니다.", type = "error")
        return()
      }
      rv_db$db <- load_recipe_db_xml(file_path)
      rv_db$format <- "xml"
    } else {
      showNotification("JSON 또는 XML 파일만 지원합니다.", type = "warning")
      return()
    }
    rv_db$filename <- file_name
  })

  observeEvent(input$db_add_recipe, {
    updateTextInput(session, "db_recipe_name", value = "")
    updateTextInput(session, "db_cooking_method", value = "raw")
    updateNumericInput(session, "db_serving_size", value = 1)
    updateTextAreaInput(session, "db_instructions", value = "")
    rv_db$ingredients <- tibble::tibble(ingredient_id = character(), ingredient_name = character(), amount_g = numeric())
  })

  observeEvent(input$db_save_recipe, {
    name_val <- input$db_recipe_name
    if (is.null(name_val) || name_val == "") {
      showNotification("요리명을 입력하세요.", type = "warning")
      return()
    }
    ing_tbl <- rv_db$ingredients
    ing_tbl <- ensure_columns(ing_tbl, c("ingredient_id", "ingredient_name", "amount_g"), default_value = NA)
    ing_tbl <- ing_tbl %>%
      mutate(
        ingredient_id = ifelse(is.na(ingredient_id) | ingredient_id == "", NA_character_, as.character(ingredient_id)),
        ingredient_name = as.character(ingredient_name),
        amount_g = as.numeric(amount_g)
      )
    if (nrow(ing_tbl) > 0) {
      name_map <- ingredients %>%
        mutate(name_norm = normalize_text(ingredient_name)) %>%
        select(ingredient_id, name_norm)
      ing_tbl <- ing_tbl %>%
        mutate(name_norm = normalize_text(ingredient_name)) %>%
        left_join(name_map, by = "name_norm") %>%
        mutate(ingredient_id = coalesce(ingredient_id.x, ingredient_id.y)) %>%
        select(-ingredient_id.x, -ingredient_id.y, -name_norm)
    }
    removed_rows <- ing_tbl %>%
      filter(is.na(ingredient_id) | ingredient_id == "")
    if (nrow(removed_rows) > 0) {
      showNotification("ingredient_id가 없는 재료는 저장에서 제외됩니다.", type = "warning")
    }
    ing_tbl <- ing_tbl %>%
      filter(!is.na(ingredient_id), ingredient_id != "")

    new_row <- tibble::tibble(
      recipe_name = name_val,
      cooking_method = ifelse(input$db_cooking_method == "", "raw", input$db_cooking_method),
      serving_size = input$db_serving_size,
      instructions = input$db_instructions,
      ingredients = list(ing_tbl %>% select(ingredient_id, amount_g))
    )
    db_tbl <- rv_db$db
    if (nrow(db_tbl) == 0) {
      rv_db$db <- new_row
    } else if (name_val %in% db_tbl$recipe_name) {
      db_tbl[db_tbl$recipe_name == name_val, ] <- new_row
      rv_db$db <- db_tbl
    } else {
      rv_db$db <- bind_rows(db_tbl, new_row)
    }
    updateSelectInput(session, "db_select", selected = name_val)
  })

  observeEvent(input$db_delete_recipe, {
    name_val <- input$db_select
    if (is.null(name_val) || name_val == "") {
      return()
    }
    db_tbl <- rv_db$db
    rv_db$db <- db_tbl %>% filter(recipe_name != name_val)
    updateSelectInput(session, "db_select", selected = "")
  })

  output$db_download <- downloadHandler(
    filename = function() {
      "recipes_db.json"
    },
    content = function(file) {
      if (!requireNamespace("jsonlite", quietly = TRUE)) {
        stop("jsonlite 패키지가 필요합니다.")
      }
      writeLines(recipe_db_to_json(rv_db$db), file)
    }
  )

  output$download_events_xlsx <- downloadHandler(
    filename = function() {
      sprintf("meal_plan_%s.xlsx", format(Sys.Date(), "%Y%m%d"))
    },
    content = function(file) {
      if (!requireNamespace("openxlsx", quietly = TRUE)) {
        stop("openxlsx 패키지가 필요합니다.")
      }
      events_tbl <- rv$events %>%
        coerce_event_types() %>%
        normalize_event_meal_fields() %>%
        mutate(
          start_date = as.character(start_date),
          end_date = as.character(end_date),
          meal_code = meal_slots
        ) %>%
        select(
          event_id,
          recipe_id,
          recipe_name,
          start_date,
          end_date,
          cooking_method,
          notes,
          meal_code,
          meal_label,
          meal_multiplier
        ) %>%
        as.data.frame()
      meta_tbl <- tibble::tibble(
        export_time = as.character(Sys.time()),
        app_version = "meal_planner"
      ) %>%
        as.data.frame()
      tryCatch(
        {
          openxlsx::write.xlsx(list(events = events_tbl, meta = meta_tbl), file)
        },
        error = function(e) {
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "error")
          openxlsx::writeData(wb, "error", data.frame(error = e$message))
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        }
      )
    }
  )

  output$download_events_overwrite <- downloadHandler(
    filename = function() {
      if (!is.null(rv$events_xlsx_name) && rv$events_xlsx_name != "") {
        rv$events_xlsx_name
      } else {
        sprintf("meal_plan_%s.xlsx", format(Sys.Date(), "%Y%m%d"))
      }
    },
    content = function(file) {
      if (!requireNamespace("openxlsx", quietly = TRUE)) {
        stop("openxlsx 패키지가 필요합니다.")
      }
      events_tbl <- rv$events %>%
        coerce_event_types() %>%
        normalize_event_meal_fields() %>%
        mutate(
          start_date = as.character(start_date),
          end_date = as.character(end_date),
          meal_code = meal_slots
        ) %>%
        select(
          event_id,
          recipe_id,
          recipe_name,
          start_date,
          end_date,
          cooking_method,
          notes,
          meal_code,
          meal_label,
          meal_multiplier
        ) %>%
        as.data.frame()
      tryCatch(
        {
          openxlsx::write.xlsx(list(events = events_tbl), file)
        },
        error = function(e) {
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "error")
          openxlsx::writeData(wb, "error", data.frame(error = e$message))
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        }
      )
    }
  )

  observeEvent(input$load_events_xlsx, {
    file_info <- input$upload_events_xlsx
    if (is.null(file_info)) {
      return()
    }
    if (!requireNamespace("openxlsx", quietly = TRUE)) {
      showNotification("openxlsx 패키지가 필요합니다.", type = "error")
      return()
    }
    events_tbl <- tryCatch(
      openxlsx::read.xlsx(file_info$datapath, sheet = "events"),
      error = function(e) {
        showNotification(paste("XLSX 로드 실패:", e$message), type = "error")
        NULL
      }
    )
    if (is.null(events_tbl) || nrow(events_tbl) == 0) {
      showNotification("events 시트가 비어 있습니다.", type = "warning")
      return()
    }
    events_tbl <- ensure_columns(
      events_tbl,
      c(
        "event_id", "recipe_id", "recipe_name", "start_date", "end_date",
        "cooking_method", "notes", "meal_code", "meal_label", "meal_multiplier", "meal_slots"
      ),
      default_value = NA
    )
    events_tbl <- events_tbl %>%
      mutate(
        event_id = as.character(event_id),
        recipe_id = as.character(recipe_id),
        recipe_name = as.character(recipe_name),
        start_date = as.Date(start_date),
        end_date = as.Date(end_date),
        cooking_method = ifelse(is.na(cooking_method) | cooking_method == "", "raw", as.character(cooking_method)),
        notes = as.character(notes),
        meal_slots = ifelse(
          !is.na(meal_code) & as.character(meal_code) != "",
          as.character(meal_code),
          as.character(meal_slots)
        ),
        meal_label = as.character(meal_label),
        meal_multiplier = suppressWarnings(as.numeric(meal_multiplier))
      )
    events_tbl <- events_tbl %>%
      mutate(end_date = dplyr::coalesce(end_date, start_date))
    if (any(is.na(events_tbl$event_id) | events_tbl$event_id == "")) {
      events_tbl$event_id <- ifelse(
        is.na(events_tbl$event_id) | events_tbl$event_id == "",
        paste0("evt-import-", seq_len(nrow(events_tbl))),
        events_tbl$event_id
      )
    }
    events_tbl <- events_tbl %>%
      coerce_event_types() %>%
      normalize_event_meal_fields()
    rv$events <- events_tbl %>%
      select(
        event_id,
        recipe_id,
        recipe_name,
        start_date,
        end_date,
        cooking_method,
        notes,
        meal_slots,
        meal_label,
        meal_multiplier
      )
    rv$events_xlsx_name <- file_info$name
  })

}

shinyApp(ui, server)
