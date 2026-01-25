# Options for invoking Emacs
EMACS = emacs
EMACSOPT = -batch --no-init-file
emacs = LCA_ALL=C $(EMACS) $(EMACSOPT) -L .

# Rule to compile elisp files
.SUFFIXES: .elc .el
.el.elc:
	@echo Compiling $<
	@$(emacs) $(BYTE_COMPILE_FLAG) -f batch-byte-compile $<

ELISP_FILES = quilt.el

ELC_FILES = $(subst .el,.elc,$(ELISP_FILES))

all: $(ELC_FILES)

.PHONY: clean

clean:
	rm $(ELC_FILES)
