FC     = gfortran
FFLAGS = -O2 -Wall -fcheck=all
export SDKROOT := $(shell xcrun --sdk macosx --show-sdk-path 2>/dev/null)

# dossier où vont les .o et les .mod
BUILD = build
# -J : gfortran écrit et cherche les .mod dans $(BUILD)
FFLAGS += -J$(BUILD)

SRCS = mod_parametres.f90 mod_maillage.f90 mod_cas_test.f90 mod_flux.f90 mod_VF.f90 mod_VF_2D.f90 \
       mod_solution_exacte.f90 mod_sortie.f90 main.f90
OBJS = $(addprefix $(BUILD)/, $(SRCS:.f90=.o))

run: $(OBJS)
	$(FC) $(FFLAGS) -o $@ $(OBJS)
	mkdir -p resultats

$(BUILD)/%.o: %.f90 | $(BUILD)
	$(FC) $(FFLAGS) -c $< -o $@

# crée le dossier s'il n'existe pas
$(BUILD):
	mkdir -p $(BUILD)

# dépendances entre modules (un module doit être compilé avant ceux qui le "use")
$(BUILD)/mod_maillage.o:        $(BUILD)/mod_parametres.o
$(BUILD)/mod_cas_test.o:        $(BUILD)/mod_parametres.o
$(BUILD)/mod_flux.o:            $(BUILD)/mod_parametres.o
$(BUILD)/mod_VF.o:              $(BUILD)/mod_parametres.o $(BUILD)/mod_flux.o
$(BUILD)/mod_VF_2D.o:           $(BUILD)/mod_parametres.o $(BUILD)/mod_flux.o
$(BUILD)/mod_solution_exacte.o: $(BUILD)/mod_parametres.o
$(BUILD)/mod_sortie.o:          $(BUILD)/mod_parametres.o
$(BUILD)/main.o:                $(filter-out $(BUILD)/main.o, $(OBJS))

# make clean : supprime la compilation, garde les résultats
clean:
	rm -rf $(BUILD) run *.png

# make cleanall : supprime aussi le dossier resultats
cleanall: clean
	rm -rf resultats
