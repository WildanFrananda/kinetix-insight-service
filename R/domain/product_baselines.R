empirical_quantile <- function(values, prob) {
  vals <- sort(as.double(values[is.finite(values)]))
  n <- length(vals)
  if (n == 0L) {
    return(0.0)
  }

  if (n == 1L) {
    return(vals[[1L]])
  }

  h <- 1.0 + (as.double(n) - 1.0) * as.double(prob)
  lo <- as.integer(floor(h))
  hi <- as.integer(ceiling(h))
  frac <- h - as.double(lo)
  return(vals[[lo]] + frac * (vals[[hi]] - vals[[lo]]))
}

fit_weight_category_baseline <- function(weight_grams, category_slugs) {
  valid <- is.finite(weight_grams) & weight_grams > 0.0
  w <- as.double(weight_grams[valid])
  c_slugs <- tolower(trimws(as.character(category_slugs[valid])))
  if (length(w) == 0L) {
    stop("weight_grams must contain positive finite observations")
  }

  global_q <- c(
    q10 = empirical_quantile(w, 0.10),
    q50 = empirical_quantile(w, 0.50),
    q90 = empirical_quantile(w, 0.90)
  )

  uniq_cats <- sort(unique(c_slugs[nzchar(c_slugs)]))
  by_category <- list()
  for (slug in uniq_cats) {
    sub_w <- w[c_slugs == slug]
    if (length(sub_w) >= 5L) {
      by_category[[slug]] <- c(
        q10 = empirical_quantile(sub_w, 0.10),
        q50 = empirical_quantile(sub_w, 0.50),
        q90 = empirical_quantile(sub_w, 0.90)
      )
    }
  }

  return(list(global = global_q, by_category = by_category))
}

predict_weight_baseline <- function(baseline, category_slugs) {
  n <- length(category_slugs)
  lo <- numeric(n)
  md <- numeric(n)
  hi <- numeric(n)

  for (i in seq_len(n)) {
    slug <- tolower(trimws(as.character(category_slugs[[i]])))
    entry <- if (nzchar(slug) && (slug %in% names(baseline$by_category))) {
      baseline$by_category[[slug]]
    } else {
      baseline$global
    }
    lo[[i]] <- entry[["q10"]]
    md[[i]] <- entry[["q50"]]
    hi[[i]] <- entry[["q90"]]
  }

  return(list(lower_grams = lo, median_grams = md, upper_grams = hi))
}

predict_category_keyword <- function(titles, descriptions = rep("", length(titles))) {
  cat_df <- kinetix_category_catalog()
  slugs <- cat_df$slug
  n <- length(titles)
  k <- length(slugs)

  keyword_rules <- list(
    "apparel" = c("shirt", "tee", "dress", "pants", "jeans", "hoodie", "jacket", "coat", "sweater", "socks", "skirt"),
    "footwear" = c("shoe", "shoes", "sneaker", "boot", "boots", "sandal", "slipper", "loafer", "heel", "footwear"),
    "accessories" = c("watch", "sunglasses", "ring", "earring", "necklace", "bracelet", "belt", "wallet", "hat", "cap"),
    "electronics" = c(
      "phone", "case", "charger", "cable", "headphone", "earbud", "speaker", "usb", "keyboard", "mouse", "battery"
    ),
    "home-furniture" = c(
      "chair", "table", "desk", "sofa", "lamp", "rug", "pillow", "blanket", "curtain", "bed", "mattress", "shelf"
    ),
    "kitchen-dining" = c(
      "pan", "pot", "knife", "bowl", "plate", "mug", "cup", "cookware", "kitchen", "bottle", "bakeware", "cutlery"
    ),
    "grocery-beverages" = c(
      "coffee", "tea", "snack", "chocolate", "cookie", "sauce", "spice", "nuts", "candy", "cereal", "drink", "organic"
    ),
    "beauty-personal-care" = c(
      "shampoo", "lotion", "cream", "serum", "vitamin", "supplement", "soap", "cleanser", "sunscreen", "skin", "hair"
    ),
    "bags-luggage" = c("backpack", "handbag", "luggage", "suitcase", "tote", "duffel", "purse", "messenger", "bag"),
    "sports-outdoors" = c("yoga", "fitness", "tent", "camping", "bicycle", "dumbbell", "gym", "outdoor", "hiking"),
    "books-stationery" = c("notebook", "pen", "pencil", "paper", "binder", "folder", "office", "journal", "book"),
    "toys-baby" = c("toy", "puzzle", "game", "baby", "diaper", "stroller", "plush", "doll", "lego", "infant")
  )

  probs <- matrix(1.0 / as.double(k), nrow = n, ncol = k)
  colnames(probs) <- slugs

  for (i in seq_len(n)) {
    txt <- normalize_product_text(paste(titles[[i]], descriptions[[i]]))
    scores <- rep(0.05, k)
    for (c_idx in seq_len(k)) {
      words <- keyword_rules[[slugs[[c_idx]]]]
      pat <- paste0("\\b(", paste(words, collapse = "|"), ")\\b")
      m <- gregexpr(pat, txt, perl = TRUE)[[1L]]
      hits <- if (length(m) == 1L && m[[1L]] == -1L) 0L else length(m)
      scores[[c_idx]] <- scores[[c_idx]] + as.double(hits)
    }
    probs[i, ] <- scores / sum(scores)
  }

  return(probs)
}
