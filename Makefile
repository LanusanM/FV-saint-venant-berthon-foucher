FC     = gfortran
FFLAGS = -O2 -Wall -fcheck=all
export SDKROOT := $(shell xcrun --sdk macosx --show-sdk-path)

OBJS = mod_parametres.o mod_cas_test.o mod_flux.o mod_VF.o mod_VF_2D.o \
       mod_solution_exacte.o mod_sortie.o main.o

run: $(OBJS)
	$(FC) $(FFLAGS) -o $@ $(OBJS)

%.o: %.f90
	$(FC) $(FFLAGS) -c $<

%.o: %.F90
	$(FC) $(FFLAGS) -c $<

mod_cas_test.o:        mod_parametres.o
mod_flux.o:            mod_parametres.o
mod_VF.o:              mod_parametres.o mod_flux.o
mod_VF_2D.o:           mod_parametres.o mod_flux.o
mod_solution_exacte.o: mod_parametres.o
mod_sortie.o:          mod_parametres.o
main.o:                $(filter-out main.o, $(OBJS))

clean:
	rm -f *.o *.mod run init.dat final.dat exacte.dat init2D.dat final2D.dat *.png