# Build the cpdf command line tools
NONDOC = cpdfyojson cpdfxmlm

DOC = cpdfutil cpdfunicodedata cpdferror cpdfsaslprep cpdfdebug cpdfjson cpdfstrftime \
      cpdfcoord cpdfattach cpdfpagespec cpdfposition cpdfpresent cpdfmetadata \
      cpdfbookmarks cpdfpage cpdftruetype cpdfremovetext \
      cpdfembed cpdffont cpdftype cpdfaddtext cpdfpad cpdfocg \
      cpdfdraft cpdfspot cpdfpagelabels cpdfcreate cpdfxobject \
      cpdfimpose cpdfchop cpdftweak cpdfprinttree cpdfua cpdftexttopdf cpdfannot \
      cpdftoc cpdfjpeg cpdfjpeg2000 cpdfpng cpdfimage cpdfdraw \
      cpdfcomposition cpdfcontent cpdfsqueeze cpdfshape cpdfcolours \
      cpdfdrawcontrol cpdfjs cpdfportfolio cpdfclip cpdfredact cpdfrasterize \
      cpdftransparency \
      cpdfcommand

MODS = $(NONDOC) $(DOC)

SOURCES = gpc.c gpcml.c saslprep.c unicode_norm.c stubs-saslprep.c \
          $(foreach x,$(MODS),$(x).ml $(x).mli) cpdfcommandrun.ml

RESULT = cpdf
ANNOTATE = true
PACKS = unix camlpdf

# -DFRONTEND is for PostgreSQL's SASLprep: see postgres_fe.h
CFLAGS = -fPIC -g -DFRONTEND
OCAMLFLAGS = -bin-annot
OCAMLNCFLAGS = -g
OCAMLBCFLAGS = -g
OCAMLLDFLAGS = -g

TARGETS := byte-code byte-code-library htdoc

LIBINSTALL_FILES = cpdf.cma libcpdf_stubs.a dllcpdf_stubs.* \
$(foreach x,$(MODS),$x.mli) $(foreach x,$(MODS),$x.cmi) \
$(foreach x,$(MODS),$x.cmti)

ifneq ($(shell ocamlopt -version),)
  TARGETS += native-code native-code-library
  LIBINSTALL_FILES += cpdf.a cpdf.cmxa $(foreach x,$(MODS),$x.cmx)
endif

all : $(TARGETS)

clean ::
	rm -rf doc foo foo2 out.pdf out2.pdf out3.pdf foo.pdf decomp.pdf *.cmt \
	*.cmti *.json test/*.pdf *.ps *.aux *.idx *.log *.out *.toc *.cut \
	*.ttf *.ttx out.png cpdf.dSYM *.trace out.txt manual/site

DOC_FILES = $(foreach x,$(DOC),$(x).mli)

install : libinstall

-include OCamlMakefile
