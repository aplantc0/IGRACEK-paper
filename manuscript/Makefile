file = paper
csl = springer-basic

.DEFAULT_GOAL := pdflatex

pdf:
	pandoc ${file}.md \
		--pdf-engine=lualatex \
		--filter pandoc-crossref \
		-M figPrefix="Fig." \
		-M tblPrefix="Table" \
		-M secPrefix="Sec." \
		--bibliography=${file}.bib \
		--citeproc --csl=${csl}.csl \
		-V mainfont='CMU Serif' \
		-V documentclass=article -V fontsize=11pt --number-sections \
		-V papersize=a4 -V geometry:margin=2.5cm -V classoption=onecolumn \
		-V hyperrefoptions:linktocpage=true \
		-V colorlinks=false -V hidelinks=false \
		-V linkcolor=blue -V citecolor=blue -V toccolor=magenta -V urlcolor=blue \
		-V header-includes="\usepackage{libertine}" \
		-V header-includes="\usepackage{lineno}" \
		-V header-includes="\usepackage[separate-uncertainty=true, multi-part-units=single]{siunitx}" \
		-V header-includes="\usepackage{datetime}" \
		-V header-includes="\usepackage{draftwatermark}" \
		-V header-includes="\SetWatermarkText{\normalfont\textnormal{Draft}}" \
		-V header-includes="\SetWatermarkColor[gray]{0.90}" \
		-V header-includes="\SetWatermarkScale{1}" \
		-V header-includes="\SetWatermarkFontSize{1cm}" \
		-V header-includes="\SetWatermarkAngle{-45}" \
		-V header-includes="\SetWatermarkHorCenter{0.95\paperwidth}" \
		-V header-includes="\SetWatermarkVerCenter{0.04\paperheight}" \
		-o ${file}.pdf

docx:
	pandoc ${file}.tex \
		--filter pandoc-crossref \
		-M figPrefix="Fig." \
		-M tblPrefix="Table" \
		--bibliography=${file}.bib \
		--citeproc --csl=${csl}.csl \
		--reference-links \
		--number-sections \
		--dpi 300 \
		-o ${file}.docx

tex:
	sed -E 's/\\?\[@([^]]+)\]/\\citep{\1}/g' $(file).md | \
	sed -E 's/@([a-zA-Z0-9:_-]+)/\\citep{\1}/g' | \
	sed -E 's/ *; */,/g' | \
	pandoc \
		--filter pandoc-crossref \
		--standalone \
		--ascii \
		--template=sn-pandoc-template.tex \
		--bibliography=$(file).bib \
		-o $(file)_temp.tex

pdflatex:
	latexmk -pdf -bibtex ${file}.tex

diff:
	latexdiff --replace-context2cmd='title,abstract,keywords' ${file}_v1.tex ${file}_v2.tex > ${file}_diff.tex
	latexmk -pdf -bibtex ${file}_diff.tex

clean:
	#latexmk -c
	latexmk -c && \
		find . -maxdepth 1 -type f \( -name "*.bbl" -o -name "*.blg" -o -name "*.pag" -o -name "*.cb*" -o -name "*.upa" \) | xargs -r rm

build: clean pdflatex diff
	$(MAKE) clean

all: build response zip sync

open:
	zathura ${file}.pdf 2>/dev/null &

open_response:
	zathura response.pdf 2>/dev/null &

edit:
	#vimx ${file}.tex
	${EDITOR} ${file}.tex

edit_response:
	${EDITOR} response.md

sync:
	#rsync -av ${file}.md ${file}.tex ${file}.pdf Makefile ~/.syncthing/work/
	rsync -av --delete . ~/.syncthing/work/IGRACEK

sync_ssh:
	rsync -av --delete ../ remote:~/Work/projects/IGRACEK --exclude='images/'

cite_count:
	grep -o '@[a-zA-Z0-9:_-]\+' ${file}.md | grep -Ev '@(fig|tbl|eq|sec)' | sort | uniq | wc -l

cite_show:
	grep -o '@[a-zA-Z0-9:_-]\+' ${file}.md | grep -Ev '@(fig|tbl|eq|sec)' | sort | uniq

zip:
	zip -r trees-submission3.zip \
		${file}.tex \
		${file}_diff.pdf \
		${file}.bib \
		sn-basic.bst \
		sn-jnl.cls \
		fig*.pdf \
		fig*.jpg \
		response.pdf

letter:
	pandoc coverletter2.md \
		--pdf-engine=lualatex \
		-V mainfont='CMU Serif' \
		-V documentclass=article \
		-V fontsize=11pt \
		-V papersize=a4 \
		-V geometry:margin=2.5cm,top=4cm \
		-V header-includes="\pagestyle{empty}" \
		-V urlcolor=blue \
		-o coverletter2.pdf

response:
	pandoc response.md \
		--pdf-engine=lualatex \
		-V mainfont='CMU Serif' \
		-V documentclass=article \
		-V fontsize=11pt \
		-V papersize=a4 \
		-V geometry:margin=4cm \
		-V header-includes="\usepackage{setspace}" \
		-V header-includes="\onehalfspacing" \
		-V header-includes="\usepackage{xcolor}" \
		-V header-includes="\definecolor{responseblue}{RGB}{0,102,204}" \
		-V header-includes="\newenvironment{response} \
			{\par\noindent\hspace{1.5em}\begingroup\color{responseblue}\ignorespaces} \
			{\endgroup\par\vspace{1.5em}}" \
		-o response.pdf

wordcount:
	texcount ${file}.tex -sub=section

