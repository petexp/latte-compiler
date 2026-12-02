GHC        = ghc
HAPPY      = happy
HAPPY_OPTS = --array --info --ghc --coerce
ALEX       = alex
ALEX_OPTS  = --ghc

# List of goals not corresponding to file names.

.PHONY : all clean distclean

# Default goal.

all : latc_llvm lib/runtime.bc

# Rules for building the parser.

src/AbsLatte.hs src/LexLatte.x src/ParLatte.y src/PrintLatte.hs : src/Latte.cf
	bnfc --haskell --functor -o src src/Latte.cf

src/%.hs : src/%.y
	${HAPPY} ${HAPPY_OPTS} -o $@ $<

src/%.hs : src/%.x
	${ALEX} ${ALEX_OPTS} -o $@ $<

latc_llvm : src/AbsLatte.hs src/LexLatte.hs src/ParLatte.hs src/PrintLatte.hs src/FrontedLatte.hs src/AbsEspresso.hs src/SimplifyLatte.hs src/GenerateEspresso.hs src/GenerateLLVM.hs src/EspressoToSSA.hs src/PrettyPrintEspresso.hs src/GenerateDot.hs src/RunLatte.hs
	${GHC} -o latc_llvm src/AbsLatte.hs src/LexLatte.hs src/ParLatte.hs src/PrintLatte.hs src/FrontedLatte.hs src/AbsEspresso.hs src/SimplifyLatte.hs src/GenerateEspresso.hs src/GenerateLLVM.hs src/EspressoToSSA.hs src/PrettyPrintEspresso.hs src/GenerateDot.hs src/RunLatte.hs

# Rule to compile src/runtime.c to lib/runtime.bc
lib/runtime.bc: src/runtime.c
	@mkdir -p lib
	clang -emit-llvm -c src/runtime.c -o lib/runtime.bc

# Rules for cleaning generated files.

clean :
	-rm -f src/*.hi src/*.o src/*.log src/*.aux src/*.dvi
	find examples -type f \( -name "*.j" -o -name "*.ll" -o -name "*.class" -o -name "*.bc" -o -name "*.dot" -o -name "*.png" \) -exec rm -f {} +

distclean : clean
	-rm -f src/AbsLatte.hs src/AbsLatte.hs.bak src/ComposOp.hs src/ComposOp.hs.bak src/DocLatte.txt src/DocLatte.txt.bak src/ErrM.hs src/ErrM.hs.bak src/LayoutLatte.hs src/LayoutLatte.hs.bak src/LexLatte.x src/LexLatte.x.bak src/ParLatte.y src/ParLatte.y.bak src/PrintLatte.hs src/PrintLatte.hs.bak src/SkelLatte.hs src/SkelLatte.hs.bak src/TestLatte.hs src/TestLatte.hs.bak src/XMLLatte.hs src/XMLLatte.hs.bak src/ASTLatte.agda src/ASTLatte.agda.bak src/ParserLatte.agda src/ParserLatte.agda.bak src/IOLib.agda src/IOLib.agda.bak src/Main.agda src/Main.agda.bak src/Latte.dtd src/Latte.dtd.bak src/TestLatte src/LexLatte.hs src/ParLatte.hs src/ParLatte.info src/ParDataLatte.hs src/Makefile latc_llvm

# EOF