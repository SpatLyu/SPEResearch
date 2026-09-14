# figures: pdf -> jpeg
.pdf2jpeg = \(pdfname, jpegname, dpi = 600){
  pdftools::pdf_convert(pdf = pdfname, format = "jpeg", filenames = jpegname, dpi = dpi)
}

.pdf2jpeg("./data_codes/schematics/schematic.pdf",
         "./manuscript/revision/figure/figure1.jpeg")

.pdf2jpeg("./data_codes/schematics/illustrative.pdf",
         "./manuscript/revision/figure/figure2.jpeg")

.pdf2jpeg("./data_codes/benchmark/uni_entropy.pdf",
         "./manuscript/revision/figure/figure3.jpeg")

.pdf2jpeg("./data_codes/benchmark/bi_association.pdf",
         "./manuscript/revision/figure/figure4.jpeg")

.pdf2jpeg("./data_codes/cases/ntl/case_ntl.pdf",
         "./manuscript/revision/figure/figure5.jpeg")

.pdf2jpeg("./data_codes/cases/hoval/case_hoval.pdf",
         "./manuscript/revision/figure/figure6.jpeg")



# references: doi -> bibtex
doi2bib = \(doi){
  return(rcrossref::cr_cn(dois = doi, format = "bibtex"))
}

doi2bib("10.1098/rspl.1895.0041")           # pearson correlation
doi2bib("10.1111/j.1467-842x.2004.00360.x") # partial correlation

doi2bib("10.2307/2332142") # moran index
doi2bib("10.1111/j.1538-4632.1995.tb00338.x") # LISA
doi2bib("10.1016/j.spasta.2018.10.001")       # ELSA

doi2bib("10.1016/j.physrep.2025.09.007")       # Information Theory
doi2bib("10.1002/j.1538-7305.1948.tb01338.x")  # Shannon Entropy
doi2bib("10.1016/j.envsoft.2021.105149")       # spatentropy r package
doi2bib("10.1007/978-981-97-2546-5_2")         # Spatial Entropy Measures
doi2bib("10.1080/13658816.2018.1511794")       # Information-theoretical V-measure
doi2bib("10.1080/24694452.2023.2223700")       # Information Consistency-Based Measures for SSH
doi2bib("10.1111/tgis.12315")                  # Boltzmann entropy for Point Patterns
doi2bib("10.3390/e23121616")                   # Boltzmann entropy for landscape gradient
doi2bib("10.1111/pirs.12646")                  # Moran eigenvector spatial filtering + Entropy
doi2bib("10.1111/j.1538-4632.2010.00803.x")    # Entropy in continuous space

doi2bib("10.2307/1912791")                   # Granger Test
doi2bib("10.1111/pirs.12144")                # Spatial Granger Test
doi2bib("10.1103/PhysRevLett.85.461")        # Transfer Entropy
doi2bib("10.1103/PhysRevLett.100.158101")    # Symbolic Transfer Entropy
doi2bib("10.1103/PhysRevLett.88.174102")     # Permutation Entropy
doi2bib("10.1016/j.chaos.2020.109962")       # Permutation Transition Entropy
doi2bib("10.1073/pnas.88.6.2297")            # Approximate Entropy
doi2bib("10.1152/ajpheart.2000.278.6.H2039") # Sample Entropy
doi2bib("10.1073/pnas.2423297122")           # Integrated Information Decomposition
doi2bib("10.1038/s41467-024-53373-4")        # Synergistic-Unique-Redundant Decomposition of Causality
doi2bib("10.1103/PhysRevLett.95.244101")     # Liang-Kleeman information flow 1
doi2bib("10.1103/PhysRevE.78.031113")        # Liang-Kleeman information flow 2
doi2bib("10.1103/PhysRevE.94.052201")        # Liang-Kleeman information flow 3


doi2bib("10.1073/pnas.1819449116")       # pattern causality 1
doi2bib("10.1073/pnas.1918269117")       # pattern causality 2
doi2bib("10.1080/13658816.2025.2581207") # geographical pattern causality

doi2bib("10.1111/pirs.12144")         # sem
doi2bib("10.1177/089443939100900106") # pc
doi2bib("10.1126/sciadv.aau4996")     # pcmci
doi2bib("10.1126/sciadv.adu6464")     # kocmi
doi2bib("10.1038/s41467-023-39983-4") # gobi

doi2bib("10.1002/9780470316726")        # stochastic simulation
doi2bib("10.1063/1.1568692")            # spatial logistic map
doi2bib("10.1103/physreva.45.3403")     # false nearest neighbour
doi2bib("10.1371/journal.pone.0044633") # delayed mutual information
doi2bib("10.1038/344734a0")             # simplex projection

doi2bib("10.1103/physreve.54.6708")       # generalized embedding theorem1
doi2bib("10.1007/bf01053745")             # generalized embedding theorem2
doi2bib("10.1007/978-3-319-58184-2")      # generalized embedding theorem3
doi2bib("10.1103/PhysRevLett.119.098301") # separability of edm
doi2bib("10.1080/02664763.2020.1720625")  # convergence of edm

doi2bib("10.1126/science.1227079")    # ccm
doi2bib("10.1038/s41467-020-16238-0") # pcm
doi2bib("10.1016/j.fmre.2023.01.007") # cmc
doi2bib("10.1093/bib/bbad281")        # cme
doi2bib("10.1038/srep07464")          # cms
doi2bib("10.1038/s41467-023-41619-6") # gccm
doi2bib("10.1890/14-1479.1")          # multispatialccm

doi2bib("10.2139/ssrn.2637764")       # sdid
doi2bib("10.1177/0160017619869781")   # srdd

doi2bib("10.1038/s41467-019-10105-3") # review1 
doi2bib("10.1038/s43017-023-00431-y") # review2
doi2bib("10.1038/s43588-020-00005-8") # quasi-experiments in data science
doi2bib("10.1038/s43588-025-00814-9") # decision-making need causal reasoning
doi2bib("10.1111/ele.70053")          # causal inference in ecological research
doi2bib("10.1111/ele.70192")          # climate change attribution in ecology

doi2bib("10.1038/nmeth.3587")           # association, correlation and causation
doi2bib("10.1111/gean.12312")           # spatial causality review
doi2bib("10.1016/j.spasta.2022.100621") # causal inference in spatial statistics
doi2bib("10.1016/j.scib.2021.10.002")   # temporally or spatially

doi2bib("10.1103/revmodphys.56.365")    # environmental lapse rate
doi2bib("10.1126/science.1082750")      # climate influence NPP
doi2bib("10.1038/s41562-025-02208-3")   # infrastructure access and health
doi2bib("10.1038/s41586-023-06522-6")   # contribution of wildfire to PM2.5 trends
doi2bib("10.1038/s41586-025-09837-8")   # protected area management

# references for word process software etc.
rcrossref::cr_cn(dois = c("10.1016/j.physrep.2025.09.007",
                          "10.1007/978-3-319-58184-2",
                          "10.1073/pnas.1819449116",
                          "10.1073/pnas.1918269117",
                          "10.1080/13658816.2025.2581207"),
                          style = "elsevier-harvard",
                          format = "text")
