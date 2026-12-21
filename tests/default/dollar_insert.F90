! ${NAME} is replaced by the value of the macro, in and out of #for loops
#define KIND 8
#define NAME x_${KIND}
real(${KIND}) :: a_${KIND}_b
integer :: ${NAME}
c = '${KIND}' // "${KIND}"
d = ${UNKNOWN} + $KIND
#for T in [real]
${T}(${KIND}) :: ${T}_${KIND}
#endfor
