isci_sayisi <- as.integer(Sys.getenv("ISCI_SAYISI", if (.Platform$OS.type == "windows") "14" else "16"))
