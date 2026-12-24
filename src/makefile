BUILD = ../build
VPATH = .:RCS:$(BUILD)

.SUFFIXES:
.SUFFIXES: .o .F90 .f90 .F .f .H .h  



LD = gfortran
CF90 = gfortran
CF77 = gfortran


PAR = 
#DEBUG_FFLAGS = -c -g -fdefault-real-8 -C -u -Xlist -O2 -std=f2003 -fimplicit-none -frange-check -fmax-errors=10 -pedantic -pedantic-errors -Waliasing -Wampersand -Wcharacter-truncation -Wline-truncation -Wsurprising -Wno-tabs -Wunderflow -ffpe-trap=invalid,zero,overflow -Wunused -Werror -O3 
DEBUG_FFLAGS = -c -g -fdefault-real-8 -C -u -Xlist -O2            -fimplicit-none -frange-check -fmax-errors=10 -pedantic -pedantic-errors -Waliasing -Wampersand -Wcharacter-truncation -Wline-truncation -Wsurprising -Wno-tabs -Wunderflow -ffpe-trap=invalid,zero,overflow -Wunused -Werror -O3 
DEBUG_FFLAGF = -c -g -fdefault-real-8 -C -u -Xlist -O2  -std=legacy               -frange-check -fmax-errors=10                            -Waliasing -Wampersand -Wcharacter-truncation -Wline-truncation -Wsurprising -Wno-tabs -Wunderflow -ffpe-trap=invalid,zero,overflow -Wunused -Werror -O3 

FFLAGS =  $(DEBUG_FFLAGS)
FFLAGF =  $(DEBUG_FFLAGF)

# run ulimit -c unlimited

F77FLG =  

F90FLG =  

LINKFLAGS =


CPPARCH = 
CPPMODEL  =  


CPPFLAGS = -traditional -P $(CPPARCH) $(CPPMODEL)

LIBS =    ./libenkfanalysis.a ./libsampling.a -lblas -lfftw3 -llapack

BINDIR = $(HOME)/bin

CPP = /usr/bin/cpp


# Rules for running cpp and updating files in $(BUILD) directory
.H.h:
	@mkdir -p $(BUILD)
	@rm -f ./$(BUILD)/$*.h
	cat MODEL.CPP $*.H | $(CPP) $(CPPFLAGS) > ./$(BUILD)/$*.h


.F90.o:
	@mkdir -p $(BUILD)
	@rm -f ./$(BUILD)/$*.f90
	@cat MODEL.CPP $*.F90 | $(CPP) $(CPPFLAGS) > ./$(BUILD)/$*.f90
	cd $(BUILD) ; $(CF90) $(FFLAGS) $(F90FLG) -o $*.o $*.f90  

.F.o:
	@mkdir -p $(BUILD)
	@rm -f ./$(BUILD)/$*.f
	@cat MODEL.CPP $*.F | $(CPP) $(CPPFLAGS) > ./$(BUILD)/$*.f
	cd $(BUILD) ; $(CF77) $(FFLAGF) $(F77FLG) -o $*.o $*.f  



include source.files
include target.mk

INC2 =$(INC1:.H=.h)
FILES =$(F90FILES) $(F77FILES) $(MODULES)
FFILES =$(F90FILES:.F90=.f90) $(F77FILES:.F=.f) $(MODULES:.F90=.f90)
OBJECTS = $(F90FILES:.F90=.o) $(F77FILES:.F=.o) 
OMOD = $(MODULES:.F90=.o) $(MODULES77:.F=.o)



all: $(TARGET) install


$(TARGET): $(INC2) $(OMOD) $(OBJECTS) 
	@mkdir -p $(BUILD)
	cd ./$(BUILD) ; $(LD) $(LINKFLAGS) -o $(TARGET) $(OMOD) $(OBJECTS) $(LIBDIR) $(LIBS) 

install:
	cp $(BUILD)/$(TARGET) $(BINDIR)

libs: libsampling.a libenkfanalysis.a

libsampling.a:
	cd ../../EnKF_sampling/lib; make BUILD=../../EnKF_seir/build

libenkfanalysis.a:
	cd ../../EnKF_analysis/lib; make BUILD=../../EnKF_seir/build

clean:
	cd ./$(BUILD) ; rm -rf *.o *.mod *.f90 rii_files

new: source depend

source:
	mksource.sh > source.files

depend:
	mkdepend_linux.pl | sort -u > depends.file

tags: $(FILES)
	ctags *.F90
	#f90tags.sh

include depends.file
