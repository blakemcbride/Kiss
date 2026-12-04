
MAIN = kiss-tutorial
LATEX = pdflatex

all: $(MAIN).pdf

$(MAIN).pdf: $(MAIN).tex chapters/*.tex
	$(LATEX) $(MAIN).tex
	$(LATEX) $(MAIN).tex

clean:
	rm -f *.aux *.log *.toc *.out *.pdf
	rm -f chapters/*.aux

.PHONY: all clean
