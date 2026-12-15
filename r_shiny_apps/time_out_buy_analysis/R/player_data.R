# ============================================================
# Player Data
# ============================================================


# Five-player starting structure

initial_players <- function(side = "T") {
  
  lapply(seq_len(5), function(i) {
    
    list(
      name = paste("Player", i),
      
      starting_cash = 800,
      
      primary = NULL,
      pistol = if (identical(side, "T")) "glock" else "p2000",
      
      armor = "none",
      defuse_kit = FALSE,
      zeus = FALSE,
      
      utilities = integer()
    )
    
  })
}


# ============================================================
# Equipment Catalog
# ============================================================

equipment_catalog <- function() {
  
  data.frame(
    
    # Item IDs
    id = c(
      
      # Equipment
      "kevlar", "helmet", "zeus", "defuse",
      
      # Pistols
      "glock", "usp", "p2000",
      "dualberettas", "p250", "fiveseven",
      "tec9", "cz75", "deagle", "r8",
      
      # Mid-tier: SMGs
      "mac10", "mp9", "mp7", "mp5sd",
      "ump45", "p90", "bizon",
      
      # Mid-tier: Heavy
      "nova", "xm1014", "sawedoff",
      "mag7", "m249", "negev",
      
      # Rifles
      "ak47", "m4a4", "m4a1s", "galil",
      "famas", "sg553", "aug", "ssg08",
      "awp", "g3sg1", "scar20",
      
      # Grenades
      "smoke", "flash", "he",
      "molotov", "incendiary", "decoy"
    ),
    
    # Display labels
    label = c(
      
      "Kevlar", "Kevlar + Helmet", "Zeus x27", "Defuse Kit",
      
      "Glock-18", "USP-S", "P2000",
      "Dual Berettas", "P250", "Five-SeveN",
      "Tec-9", "CZ75-Auto", "Desert Eagle", "R8 Revolver",
      
      "MAC-10", "MP9", "MP7", "MP5-SD",
      "UMP-45", "P90", "PP-Bizon",
      
      "Nova", "XM1014", "Sawed-Off",
      "MAG-7", "M249", "Negev",
      
      "AK-47", "M4A4", "M4A1-S", "Galil AR",
      "FAMAS", "SG 553", "AUG", "SSG 08",
      "AWP", "G3SG1", "SCAR-20",
      
      "Smoke Grenade", "Flashbang", "HE Grenade",
      "Molotov", "Incendiary Grenade", "Decoy Grenade"
    ),
    
    # Categories
    category = c(
      rep("Armor", 2),
      rep("Equipment", 2),
      rep("Pistols", 10),
      rep("SMGs", 7),
      rep("Heavy", 6),
      rep("Rifles", 11),
      rep("Utilities", 6)
    ),
    
    # Prices
    price = c(
      
      650, 1000, 200, 400,
      
      200, 200, 200, 300, 300,
      500, 500, 500, 700, 600,
      
      1050, 1250, 1400, 1400,
      1200, 2350, 1300,
      
      1050, 2000, 1100,
      1300, 5200, 1700,
      
      2700, 2900, 2900, 1800, 1950,
      3000, 3300, 1700, 4750, 5000, 5000,
      
      300, 200, 300, 400, 500, 50
    ),
    
    # Selection slots
    slot = c(
      rep("armor", 2),
      "zeus",
      "defuse",
      rep("pistol", 10),
      rep("primary", 24),
      rep("utility", 6)
    ),
    
    # Available side
    side = c(
      
      # Equipment
      "Both", "Both", "Both", "CT",
      
      # Pistols
      "T", "CT", "CT",
      "Both", "Both", "CT",
      "T", "Both", "Both", "Both",
      
      # SMGs
      "T", "CT", "Both", "Both",
      "Both", "Both", "Both",
      
      # Heavy
      "Both", "Both", "T", "CT", "Both", "Both",
      
      # Rifles
      "T", "CT", "CT", "T",
      "CT", "T", "CT", "Both",
      "Both", "T", "CT",
      
      # Grenades
      "Both", "Both", "Both", "T", "CT", "Both"
    ),
    
    stringsAsFactors = FALSE
  )
}