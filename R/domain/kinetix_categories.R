kinetix_category_catalog <- function() {
  return(
    data.frame(
      class_id = 0L:11L,
      slug = c(
        "apparel",
        "footwear",
        "accessories",
        "electronics",
        "home-furniture",
        "kitchen-dining",
        "grocery-beverages",
        "beauty-personal-care",
        "bags-luggage",
        "sports-outdoors",
        "books-stationery",
        "toys-baby"
      ),
      name = c(
        "Apparel",
        "Footwear",
        "Accessories",
        "Electronics",
        "Home & Furniture",
        "Kitchen & Dining",
        "Grocery & Beverages",
        "Beauty & Personal Care",
        "Bags & Luggage",
        "Sports & Outdoors",
        "Books & Stationery",
        "Toys & Baby"
      ),
      stringsAsFactors = FALSE
    )
  )
}

category_slug_to_id <- function(slug) {
  cat_df <- kinetix_category_catalog()
  idx <- match(tolower(trimws(as.character(slug))), cat_df$slug)
  if (is.na(idx)) {
    return(-1L)
  }

  return(cat_df$class_id[[idx]])
}

map_abo_product_type <- function(product_type) {
  pt <- toupper(trimws(as.character(product_type)))
  if (!nzchar(pt)) {
    return("")
  }

  exact_map <- c(
    SHIRT = "apparel",
    DRESS = "apparel",
    PANTS = "apparel",
    SHORTS = "apparel",
    SWEATER = "apparel",
    COAT = "apparel",
    JACKET = "apparel",
    BLAZER = "apparel",
    SKIRT = "apparel",
    UNDERPANTS = "apparel",
    BRA = "apparel",
    SOCKS = "apparel",
    SOCKSHOSIERY = "apparel",
    SLEEPWEAR = "apparel",
    SWIMWEAR = "apparel",
    APPAREL = "apparel",
    OUTERWEAR = "apparel",
    SUIT = "apparel",
    TUNIC = "apparel",
    PAJAMAS = "apparel",
    ROBE = "apparel",
    SHOES = "footwear",
    BOOT = "footwear",
    SANDAL = "footwear",
    TECHNICAL_SPORT_SHOE = "footwear",
    SLIPPER = "footwear",
    FOOTWEAR = "footwear",
    WATCH = "accessories",
    SUNGLASSES = "accessories",
    EYEGLASS_FRAME = "accessories",
    FINERING = "accessories",
    FINEEARRING = "accessories",
    FINENECKLACEBRACELETANKLET = "accessories",
    FASHIONEARRING = "accessories",
    FASHIONNECKLACEBRACELETANKLET = "accessories",
    FASHIONRING = "accessories",
    HAT = "accessories",
    BELT = "accessories",
    SCARF = "accessories",
    NECKTIE = "accessories",
    WALLET = "accessories",
    JEWELRY = "accessories",
    CELLULAR_PHONE_CASE = "electronics",
    HEADPHONES = "electronics",
    SPEAKERS = "electronics",
    ELECTRONIC_CABLE = "electronics",
    BATTERY = "electronics",
    POWER_BANK = "electronics",
    COMPUTER_ADD_ON = "electronics",
    KEYBOARDS = "electronics",
    INPUT_MOUSE = "electronics",
    MONITOR = "electronics",
    FLASH_MEMORY = "electronics",
    CHARGING_ADAPTER = "electronics",
    SCREEN_PROTECTOR = "electronics",
    CONSUMER_ELECTRONICS = "electronics",
    CAMERA_OTHER_ACCESSORIES = "electronics",
    CHAIR = "home-furniture",
    TABLE = "home-furniture",
    DESK = "home-furniture",
    SOFA = "home-furniture",
    BED = "home-furniture",
    BED_FRAME = "home-furniture",
    MATTRESS = "home-furniture",
    CABINET = "home-furniture",
    SHELF = "home-furniture",
    OTTOMAN = "home-furniture",
    BENCH = "home-furniture",
    STOOL_SEATING = "home-furniture",
    RUG = "home-furniture",
    LAMP = "home-furniture",
    LIGHT_FIXTURE = "home-furniture",
    LIGHT_BULB = "home-furniture",
    PILLOW = "home-furniture",
    BLANKET = "home-furniture",
    HOME_BED_AND_BATH = "home-furniture",
    HOME_FURNITURE_AND_DECOR = "home-furniture",
    HOME_LIGHTING_AND_LAMPS = "home-furniture",
    CURTAIN = "home-furniture",
    CLOCK = "home-furniture",
    MIRROR = "home-furniture",
    WALL_ART = "home-furniture",
    PICTURE_FRAME = "home-furniture",
    STORAGE_BOX = "home-furniture",
    HOME = "home-furniture",
    KITCHEN = "kitchen-dining",
    DRINKING_CUP = "kitchen-dining",
    DISHWARE_BOWL = "kitchen-dining",
    DISHWARE_PLATE = "kitchen-dining",
    COOKWARE = "kitchen-dining",
    SAUTE_FRY_PAN = "kitchen-dining",
    COOKING_POT = "kitchen-dining",
    BAKEWARE = "kitchen-dining",
    FLATWARE = "kitchen-dining",
    CUTTING_BOARD = "kitchen-dining",
    FOOD_STORAGE_CONTAINER = "kitchen-dining",
    KITCHEN_KNIFE = "kitchen-dining",
    COFFEE_MAKER = "kitchen-dining",
    WATER_BOTTLE = "kitchen-dining",
    GROCERY = "grocery-beverages",
    COFFEE = "grocery-beverages",
    TEA = "grocery-beverages",
    SNACK_FOOD_BAR = "grocery-beverages",
    SNACK_CHIP_AND_CRISP = "grocery-beverages",
    NUTS = "grocery-beverages",
    CANDY = "grocery-beverages",
    CHOCOLATE_CANDY = "grocery-beverages",
    COOKIE = "grocery-beverages",
    HERB = "grocery-beverages",
    CULINARY_SALT = "grocery-beverages",
    SAUCE = "grocery-beverages",
    BEVERAGE = "grocery-beverages",
    FRUIT = "grocery-beverages",
    CEREAL = "grocery-beverages",
    DRINK_FLAVORED = "grocery-beverages",
    BEAUTY = "beauty-personal-care",
    SKIN_MOISTURIZER = "beauty-personal-care",
    SKIN_CLEANING_AGENT = "beauty-personal-care",
    SHAMPOO = "beauty-personal-care",
    HAIR_STYLING_AGENT = "beauty-personal-care",
    HEALTH_PERSONAL_CARE = "beauty-personal-care",
    VITAMIN = "beauty-personal-care",
    HERBAL_SUPPLEMENT = "beauty-personal-care",
    DIETARY_SUPPLEMENT = "beauty-personal-care",
    PERSONAL_CARE_APPLIANCE = "beauty-personal-care",
    COSMETIC_BRUSH = "beauty-personal-care",
    SUNSCREEN = "beauty-personal-care",
    DEODORANT = "beauty-personal-care",
    BACKPACK = "bags-luggage",
    HANDBAG = "bags-luggage",
    SUITCASE = "bags-luggage",
    LUGGAGE = "bags-luggage",
    DUFFEL_BAG = "bags-luggage",
    TOTE_BAG = "bags-luggage",
    MESSENGER_BAG = "bags-luggage",
    PORTABLE_ELECTRONIC_DEVICE_COVER = "bags-luggage",
    SPORTING_GOODS = "sports-outdoors",
    OUTDOOR_RECREATION_PRODUCT = "sports-outdoors",
    EXERCISE_MAT = "sports-outdoors",
    FITNESS_BENCH = "sports-outdoors",
    TENT = "sports-outdoors",
    SLEEPING_BAG = "sports-outdoors",
    BICYCLE = "sports-outdoors",
    OFFICE_PRODUCTS = "books-stationery",
    WRITING_INSTRUMENT = "books-stationery",
    BLANK_BOOK = "books-stationery",
    PAPER_PRODUCT = "books-stationery",
    ABIS_BOOK = "books-stationery",
    BOOK = "books-stationery",
    STATIONERY = "books-stationery",
    FILE_FOLDER = "books-stationery",
    TOYS_AND_GAMES = "toys-baby",
    TOY_FIGURE = "toys-baby",
    BOARD_GAME = "toys-baby",
    PUZZLES = "toys-baby",
    BABY_PRODUCT = "toys-baby",
    STROLLER = "toys-baby",
    DIAPER = "toys-baby",
    PLUSH_TOY = "toys-baby"
  )

  if (pt %in% names(exact_map)) {
    return(unname(exact_map[[pt]]))
  }

  if (grepl("SHOE|BOOT|SANDAL|SLIPPER|SNEAKER|FOOTWEAR", pt)) {
    return("footwear")
  }
  if (grepl("SHIRT|DRESS|PANT|JEAN|COAT|JACKET|SWEATER|SOCK|APPAREL|CLOTH|VEST|SKIRT|HOODIE|SHORTS", pt)) {
    return("apparel")
  }
  if (grepl("WATCH|RING|EARRING|NECKLACE|BRACELET|JEWEL|GLASSES|BELT|HAT|SCARF|WALLET|CAP", pt)) {
    return("accessories")
  }
  if (grepl("PHONE|CABLE|HEADPHONE|SPEAKER|CHARGER|COMPUTER|ELECTRONIC|CAMERA|BATTERY|AUDIO|MOUSE|KEYBOARD", pt)) {
    return("electronics")
  }
  if (grepl("CHAIR|TABLE|DESK|SOFA|BED|MATTRESS|CABINET|SHELF|LAMP|LIGHT|RUG|PILLOW|FURNITURE|CURTAIN|DECOR", pt)) {
    return("home-furniture")
  }
  if (grepl("KITCHEN|COOK|PAN|POT|BOWL|PLATE|CUP|MUG|DISH|BAKE|CUTLERY|FLATWARE|UTENSIL|THERMOS|BOTTLE", pt)) {
    return("kitchen-dining")
  }
  if (grepl("GROCERY|FOOD|COFFEE|TEA|SNACK|CANDY|CHOCOLATE|SPICE|SAUCE|DRINK|BEVERAGE|NUT|COOKIE|OIL", pt)) {
    return("grocery-beverages")
  }
  if (grepl("BEAUTY|SKIN|HAIR|SHAMPOO|LOTION|CREAM|COSMETIC|HEALTH|VITAMIN|SUPPLEMENT|SOAP|TOOTH", pt)) {
    return("beauty-personal-care")
  }
  if (grepl("BAG|LUGGAGE|SUITCASE|BACKPACK|PURSE|TOTE|POUCH|BRIEFCASE", pt)) {
    return("bags-luggage")
  }
  if (grepl("SPORT|FITNESS|OUTDOOR|CAMP|YOGA|BIKE|CYCLE|DUMBBELL|GYM|SWIM|GOLF|TENNIS", pt)) {
    return("sports-outdoors")
  }
  if (grepl("OFFICE|PAPER|PEN|PENCIL|NOTEBOOK|BOOK|BINDER|FOLDER|STATIONERY|DESK_PAD", pt)) {
    return("books-stationery")
  }
  if (grepl("TOY|GAME|PUZZLE|BABY|INFANT|DIAPER|STROLLER|DOLL|PLUSH", pt)) {
    return("toys-baby")
  }

  return("")
}
