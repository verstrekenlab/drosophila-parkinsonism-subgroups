library(jsonlite)

### Jaccard similarity

### define groups based on sleep features:
behA <- c("Gdh", "Lrrk","CG5608", "vham89", "eIF4G", "Omi", "Vps13", "Vps35", "Synj", "Tango14", "Dj1aDj1b", "iPLA2VIA", "Rab39","GBA", "Punch", "Rme8")
behB <- c("CHCHD2", "Pink1", "Auxillin", "nutcracker", "CG32000", "Coq2", "Loqs", "park" )
### trees based on genetic interaction:
GI1 <- c("Punch", "Pink1","Auxillin", "Vps13", "CHCHD2","Rab39", "Omi","nutcracker","Vps35","Gdh", "park","CG32000")
GI2 <- c("Tango14","Lrrk","Dj1aDj1b", "iPLA2VIA","GBA","Synj","eIF4G","CG5608","Rme8","Coq2", "Loqs", "vham89")


groups <- list(
  sleep = list(
    behA=behA,
    behB=behB
        
  ),
  gi = list(
    GI1=GI1,
    GI2=GI2
            
  )
)
jsonlite::write_json(x = groups, path = "database.json")
