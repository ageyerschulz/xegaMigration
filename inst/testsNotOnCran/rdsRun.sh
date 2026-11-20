#!/bin/sh

NPIDS=$2

R_CMD="Rscript --no-save --quiet"

for ((I=0; I<NPIDS; I++))
do
   $R_CMD $1 $I $NPIDS &   
done

wait
