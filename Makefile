# compiler, linker and flags
ffcommon = -Wall -pedantic -std=f2018 -Wextra -Wno-compare-reals -fdefault-real-8 -fdefault-double-8 -cpp -fmax-errors=5 
#-fmax-stack-var-size=0

#cc = gfortran $(ffcommon) -march=native -O3 -Ofast
cc = gfortran $(ffcommon) -g -fcheck=all -ffpe-trap=invalid,zero,overflow -DDEBUG

# for profiling
#cc = gfortran $(ffcommon) -g -ggdb -pg

# path to sources and objects

dir = src
vpath %.f90 $(dir)
vpath %.o $(dir)

# object files

modobjects = \
             $(dir)/day2601.o \
             $(dir)/day2602.o \
             $(dir)/day2603.o \
             $(dir)/day2604.o \
             $(dir)/day2605.o \
             $(dir)/day2606.o \
             $(dir)/day2607.o \
             $(dir)/day2608.o \
             $(dir)/day2609.o \
             $(dir)/day2610.o \
             $(dir)/day2611.o \
	     $(dir)/parse.o \
	     $(dir)/pqueue.o

main1 = main.o

norobjects =

allobjects = $(norobjects) $(modobjects) $(main1)

# modules
modules =

ifdef OS
    exe = aoc.exe
else
    exe = aoc.x
endif

ldir = ./graphlib
libs = graph
idir = ./graphlib/include


# default goal and dependencies
$(exe) : $(modobjects) Makefile $(main1) $(norobjects)
	$(cc) -o $@ $(modobjects) $(main1) $(norobjects) -L$(ldir) -l$(libs)
#	$(cc) -L$(ldir) -o $@ $(modobjects) $(main1) $(norobjects) $(libs)

$(modules) $(allobjects) : Makefile

$(norobjects) : $(modobjects)

# Explicit module dependencies also make a parallel or incremental build valid.
$(dir)/day2601.o : $(dir)/parse.o
$(dir)/day2601.o : $(dir)/pqueue.o

#.f.o:
%.o : %.f90
	$(cc) -I$(idir) -c $< -o $@

# one phoney target
clean :
	$(RM) $(dir)/*.o *.mod

# end of makefile
