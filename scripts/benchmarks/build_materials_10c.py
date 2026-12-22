"""Generate bilingual static teaching materials from curated, source-checked text.
Requires Python 3 and WeasyPrint; no R output is simulated by this generator.
"""
from pathlib import Path
from html import escape
import sys
from weasyprint import HTML
root=Path(sys.argv[1]).resolve()
out=root/'docs'/'10C'; out.mkdir(parents=True,exist_ok=True)
V='0.99.0.9002'
css='''@page {size:A4; margin:15mm 15mm 16mm; @bottom-left {content:"rsmFlow · 0.99.0.9002"; font:9pt "Lato";color:#52636b} @bottom-right {content:counter(page) " / " counter(pages);font:9pt "Lato";color:#52636b}}
*{box-sizing:border-box}body{font:12pt/1.48 Lato,"DejaVu Sans",sans-serif;color:#193039;margin:0;background:white}main{max-width:850px;margin:auto}h1{font-size:29pt;line-height:1.07;margin:8pt 0 12pt;color:#124f55;letter-spacing:-.5pt}h2{font-size:17pt;line-height:1.14;color:#124f55;margin:14pt 0 5pt}h3{font-size:12pt;color:#124f55;margin:7pt 0 3pt}p{margin:5pt 0 8pt}ul{padding-left:17pt;margin:5pt 0 10pt}li{margin:3pt 0}.kicker{font-size:9pt;letter-spacing:1.3pt;text-transform:uppercase;font-weight:bold;color:#53666d;border-top:5pt solid #177b78;padding-top:9pt}.lede{font-size:13pt;line-height:1.4;color:#40565c}.page{break-after:page}.page:last-child{break-after:auto}pre{font:10pt/1.4 "DejaVu Sans Mono",monospace;white-space:pre-wrap;overflow-wrap:anywhere;background:#f0f5f4;padding:9pt 10pt;border-left:3pt solid #177b78;margin:6pt 0 9pt;break-inside:avoid}code{font:9.4pt "DejaVu Sans Mono",monospace;color:#234e58}pre code{font:inherit;color:inherit}.note{border-left:3pt solid #ad742d;background:#fcf5e8;padding:7pt 10pt;font-size:10pt;margin:9pt 0}.small{font-size:9pt;color:#52636b}.group{break-inside:avoid;margin:7pt 0}.group h3{border-bottom:1pt solid #b8cdcd;padding-bottom:3pt}table{width:100%;border-collapse:collapse;margin:7pt 0 10pt;font-size:10pt}th,td{text-align:left;vertical-align:top;padding:5pt 6pt;border-bottom:.7pt solid #cbd8d8}th{background:#e4efed;color:#174e53}a{color:#12677a} .steps{margin:9pt 0}.step{display:table;width:100%;border:1pt solid #c4d8d6;border-radius:6pt;padding:8pt 10pt;break-inside:avoid;background:#f5f9f8}.num{display:table-cell;width:33pt;vertical-align:middle;font-size:22pt;font-weight:bold;color:#177b78}.stepbody{display:table-cell;vertical-align:middle}.stepbody strong{font-size:12pt;color:#124f55}.arrow{text-align:center;color:#177b78;font-size:16pt;line-height:1.0;margin:2pt}.twocol{display:table;width:100%;table-layout:fixed}.col{display:table-cell;width:50%;vertical-align:top;padding:0 7pt}.col:first-child{padding-left:0}.col:last-child{padding-right:0}.tight{font-size:11pt;line-height:1.35}.tight h3{font-size:12pt}.tight pre{font-size:9pt;padding:5pt 6pt;margin:3pt 0 5pt}.tight p{margin:2pt 0 5pt}.ref{font-size:9pt;overflow-wrap:anywhere}.formula{font-size:13pt;color:#124f55;background:#edf4f2;padding:8pt 10pt;text-align:center;margin:8pt 0} @media screen{body{background:#eaf0ef;padding:24px}main{background:white;padding:30px;box-shadow:0 2px 12px #ccd9d6}.page{margin-bottom:30px;padding-bottom:22px;border-bottom:1px solid #d0dddd}.page:last-child{border:0;margin-bottom:0}} @media screen and (max-width:640px){body{padding:0}main{padding:18px}.twocol,.col{display:block;width:100%;padding:0}h1{font-size:24pt}}'''

def code(s):return '<pre><code>'+escape(s.strip())+'</code></pre>'
def p(s):return '<p>'+s+'</p>'
def h(s):return '<h2>'+s+'</h2>'
def note(s):return '<div class="note">'+s+'</div>'
def group(t,s,c=''):return '<div class="group"><h3>'+t+'</h3>'+p(s)+(code(c) if c else '')+'</div>'
def page(k,t,body,lead=''):return '<section class="page"><div class="kicker">rsmFlow / '+k+'</div><h1>'+t+'</h1>'+(f'<p class="lede">{lead}</p>' if lead else '')+body+'</section>'
def emit(name,lang,title,body):
 s=f'<!doctype html><html lang="{lang}"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>{escape(title)} | rsmFlow</title><style>{css}</style></head><body><main>{body}</main></body></html>'
 f=out/(name+'.html'); f.write_text(s,encoding='utf-8'); HTML(filename=str(f)).write_pdf(str(f.with_suffix('.pdf')))

setup="""library(rsmFlow)
set.seed(101)
d <- expand.grid(N=c(0,25,50,75,100),
                 P=c(0,12.5,25,37.5,50), rep=1:2)
d$a <- with(d,10-((N-60)/50)^2-((P-20)/25)^2) +
  rnorm(nrow(d),0,.08)
d$b <- with(d,8-((N-30)/50)^2-((P-40)/25)^2) +
  rnorm(nrow(d),0,.08)
f <- rsm_fit_polynomial(d,'a',c('N','P'),
                       coding='auto',select=FALSE)"""
audit="""rsm_design_audit(f)
rsm_polynomial_anova(f)$lack_of_fit
rsm_fit_statistics(f)
cv <- rsm_cv_polynomial(f,folds=5,seed=101)
cv$fold_status
rsm_predict_original(f,data.frame(N=50,P=25),
                     interval='confidence')"""
# Use entire ANOVA object rather than assuming a field name.
audit=audit.replace('rsm_polynomial_anova(f)$lack_of_fit','rsm_polynomial_anova(f)')
geometry="""rsm_canonical_details(f)
rsm_ridge_restricted(f,radii=c(0,.5,1))
e <- rsm_efficiency_extrema(f,response_price=1000,
                          factor_cost=c(N=3,P=2))
e$technical$maximum
e$economic$maximum
b <- rsm_bootstrap_polynomial(f,B=99,seed=104)
b$intervals
table(b$status)"""
multi="""m <- rsm_fit_many(d,c('a','b'),c('N','P'),
                  coding='auto',select=FALSE,
                  sample_policy='common')
g <- c(a='max',b='max')
L <- list(a=list(low=6,high=10),
          b=list(low=4,high=8))
s <- rsm_multi_compare(m,g,L,grid_n=7,region='hull')
s$solutions
rsm_multi_contract(m)
rsm_response_dependence(m,sample='common')$matrices"""
outputs="""out <- Sys.getenv('RSMFLOW_MANUAL_OUT',unset=tempdir())
s2 <- rsm_surface2d_data(f,n=31,region='hull')
tabs <- rsm_report_tables(f,'fit',language='pt')
if (requireNamespace('ggplot2',quietly=TRUE) &&
    packageVersion('ggplot2') >= '3.4.0') {
  p <- rsm_plot_surface2d(s2,'contour','pt',
       labels=c(N='N (kg/ha)',P='P (kg/ha)'))
  rsm_save_figure(p,file.path(out,'rsm-contour.pdf'),
                  overwrite=TRUE)
} else message('SKIP: ggplot2 >= 3.4.0 required')
if (requireNamespace('openxlsx',quietly=TRUE)) {
  rsm_export_table(tabs[[1]],
    file.path(out,'rsm-table.xlsx'),overwrite=TRUE)
} else message('SKIP: openxlsx required')"""
regular="""r <- rsm_regularized_fit(d,'a',c('N','P'),
                         method='ridge',lambda=.01)
rsm_regularized_predict(r,d[1:3,])
rcv <- rsm_regularized_cv(d,'a',c('N','P'),
          methods=c('ols','ridge','lasso'),
          lambdas=c(.01,.1),outer=3,inner=2,seed=111)
rcv$summary
rcv$fold_status
sessionInfo()"""
texts={
'pt':{
'cheat_title':'Guia rápido de superfície de resposta','cheat_lead':'Da parcela experimental à decisão, em duas ou três variáveis quantitativas.',
'cheat_groups':[
('01 · Ajustar','<code>d</code>: tabela com doses N, P e resposta y. Cada linha deve representar a unidade experimental.','f <- rsm_fit_polynomial(d,"y",c("N","P"),\n  coding="auto",select=FALSE)'),
('02 · Diagnosticar','Posto, falta de ajuste, influência e erro preditivo agrupado.','rsm_design_audit(f)\nrsm_polynomial_anova(f)\nrsm_influence(f)\nrsm_cv_polynomial(f,folds=5)'),
('03 · Interpretar e decidir','Máximo restrito não é necessariamente o ponto estacionário.','rsm_canonical_details(f)\nrsm_efficiency_extrema(f)\nrsm_bootstrap_polynomial(f,B=999)'),
('04 · Múltiplas respostas','Defina metas g e limites L nomeados; m é um ajuste múltiplo.','rsm_multi_compare(m,g,L,region="hull")\nrsm_bootstrap_many(m,g,L,B=999)'),
('05 · Publicar','s2 é uma malha do ajuste; exporte a tabela sem perder os dados brutos.','s2 <- rsm_surface2d_data(f)\nrsm_plot_surface2d(s2,"contour","pt")\nrsm_report_tables(f,"fit",language="pt")'),
('06 · Predição flexível','Validação aninhada por condição experimental; não confunda regularização e inferência.','rsm_regularized_cv(d,"y",c("N","P"),\n  methods=c("ols","ridge","lasso"))')],
'cheat_note':'Antes de recomendar: confirme unidades, região, bloco, independência dos erros, disponibilidade dos intervalos e validação externa. A folha é uma referência de chamadas, não um script completo. Consulte as vinhetas 01, 02, 04, 09, 10 e 11. R ainda não executado nesta versão.',
'info_title':'Da pergunta ao ótimo experimental','info_lead':'Fluxo de decisões e pontos de parada para uma análise defensável.',
'steps':[('Definir o problema','Resposta, unidade experimental, fatores, limites e critérios de decisão.'),('Auditar o delineamento','Posto completo? Repetições? Compare precisão na mesma região. Se não, revisar o delineamento.'),('Ajustar e diagnosticar','Modelo quadrático hierárquico; para contagens ou saturação, avaliar GLM ou modelo não linear. Verificar resíduos e falta de ajuste.'),('Validar predição','Agrupar condições repetidas; para regularização, ajustar e selecionar hiperparâmetros apenas no treinamento.'),('Otimizar e quantificar incerteza','Distinguir ótimo técnico, econômico e compromisso Pareto; explicitar caixa ou casco, restrições e falhas bootstrap.'),('Confirmar e comunicar','Ensaio de confirmação independente; gráficos com unidades e dados observados; tabelas editáveis e registro da sessão.')],
'info_note':'Pontos de parada: posto deficiente, erro sistemático, extrapolação sem suporte, ausência de convergência ou cobertura insuficiente. Não converter um resultado de malha em garantia contínua. Este diagrama descreve o fluxo metodológico, não resultados executados.',
'manual_title':'Manual prático · análise agronômica','manual_lead':'Um experimento simulado, da modelagem à publicação. Material de ensino da versão 0.99.0.9002.',
'headings':['Planejamento e ajuste','Diagnóstico e predição','Ótimos e incerteza','Decisão multirresposta','Figuras, exportação e validação'],
'lead1':'Considere 25 condições de adubação N × P, cada uma com duas parcelas hipotéticas independentes. As doses estão em kg/ha; a é produtividade em t/ha e b um índice de qualidade sem unidade. O desenho não representa ensaio real; os valores e preços são ilustrativos. A ordem gerada não é uma randomização de campo.',
'plan':'Antes de coletar dados, compare CCD, CCF, CCI e BBD com região, ordem e orçamento declarados. Use <code>rsm_classical_design()</code>, <code>rsm_design_criteria()</code> e <code>rsm_design_dispersion()</code>. D e A podem ser expressos como informação ou perda; verifique o sentido da métrica. Para blocos fixos, acrescente a coluna block e informe o nível nas predições e decisões.',
'math':'Modelo de segunda ordem (Lenth, 2009):',
'fitnote':'A API polinomial Gaussiana recente aceita 2 ou 3 fatores. A codificação automática usa centro e escala da região declarada. A API regularizada aceita 2 a 4 fatores, sem estender automaticamente os módulos de decisão.',
'diag':'O erro puro deriva de repetições nas mesmas condições; falta de ajuste compara o modelo com uma referência mais flexível. Testes usuais requerem os pressupostos do modelo, inclusive independência e homocedasticidade. Investigue observações influentes, não as remova automaticamente. Em blocos fixos, a referência pode incluir interação bloco × condição.',
'cv':'Agrupar as mesmas doses entre partições evita vazamento entre réplicas. A predição com intervalo de confiança se refere à média ajustada, não a uma nova parcela. Se selecionar termos, preserve hierarquia e faça a seleção dentro do treinamento; a inferência usual após seleção não incorpora essa busca.',
'branch':'Para contagens com exposição comparável, avalie <code>rsm_glm_fit()</code> e dispersão. Para saturação, use <code>rsm_nonlinear_fit()</code> com modelo e valores iniciais justificados; verifique identificabilidade e convergência. Consulte a vinheta 03.',
'geometry':'O ponto estacionário decorre do gradiente nulo; autovalores classificam curvatura na escala de análise. Uma sela ou ponto externo não é um máximo operacional. A busca por faces e vértices retorna extremos na caixa declarada; não certifica ótimo no casco convexo.',
'economy':'Com preço p por t, custos c por kg e referência x₀, a margem prevista é pŷ(x) menos custos incrementais e fixos. Os preços usados no código são hipotéticos. Compare cenários com <code>rsm_economic_sensitivity()</code>. Confirme a solução em novo experimento.',
'boot':'B = 99 é apenas demonstração. Resíduos exigem erros intercambiáveis e homocedásticos; o paramétrico acrescenta normalidade. Pares alteram o delineamento; nesta API são vedados com blocos fixos. BCa exige estatística regular personalizada e pares iid. Informe réplicas válidas, falhas e massa na fronteira. Intervalos marginais não são simultâneos, e a cobertura nominal não é garantida (Wan et al., 2016).',
'multi':'Metas e limites são preferências hipotéticas, não limites de confiança. Uma solução Pareto não é dominada entre candidatos viáveis avaliados; projeções em dois eixos devem preservar a classificação original. A desejabilidade global pondera as respostas ativas (Derringer e Suich, 1980).',
'joint':'O casco restringe o suporte de busca; a malha é discreta. Para incerteza conjunta, <code>rsm_bootstrap_many()</code> reamostra vetores alinhados de erros. Verifique amostra comum, covariância e réplicas completas; os intervalos continuam marginais. Compare preferências por <code>rsm_multi_sensitivity()</code>. Consulte a vinheta 09.',
'output':'ggplot2 ≥ 3.4.0 é necessário para os gráficos estáticos; plotly para volumes e isosuperfícies. Os exportadores de tabela usam dependências opcionais. Excel preserva uma aba de dados brutos; o Word requer officer e flextable; LaTeX gera fragmento. A exportação estática 3D está pendente. Use <code>language="en"</code> para inglês.',
'reg':'Ridge, LASSO e ANN-L1 são alternativas preditivas; padronizar dentro das partições e ajustar hiperparâmetros em validação aninhada agrupada. A rede não reproduz integralmente Aftab et al. (2026). Não há inferência bootstrap ou otimização certificada para a nova API regularizada. Estudos ADEMP devem preservar sementes, falhas e erro Monte Carlo (Morris et al., 2019).',
'final':'Status: os materiais são estáticos e o código é preparado, não executado em R. Validação de exportadores, vinhetas, Shiny, testthat e R CMD check permanece pendente. Pilotos independentes anteriores encontraram cobertura abaixo da nominal em vários cenários. Não use os resultados como recomendação agronômica.'},
'en':{
'cheat_title':'Response surface quick reference','cheat_lead':'From experimental plot to decision, for two or three quantitative factors.',
'cheat_groups':[
('01 · Fit','<code>d</code>: data frame with N, P rates and response y. Each row represents an experimental unit.','f <- rsm_fit_polynomial(d,"y",c("N","P"),\n  coding="auto",select=FALSE)'),
('02 · Diagnose','Rank, lack of fit, influence and grouped predictive error.','rsm_design_audit(f)\nrsm_polynomial_anova(f)\nrsm_influence(f)\nrsm_cv_polynomial(f,folds=5)'),
('03 · Interpret and decide','A constrained maximum need not be the stationary point.','rsm_canonical_details(f)\nrsm_efficiency_extrema(f)\nrsm_bootstrap_polynomial(f,B=999)'),
('04 · Multiple responses','Set named goals g and limits L; m is a multiple-response fit.','rsm_multi_compare(m,g,L,region="hull")\nrsm_bootstrap_many(m,g,L,B=999)'),
('05 · Publish','s2 is a prediction grid; retain raw numeric table data.','s2 <- rsm_surface2d_data(f)\nrsm_plot_surface2d(s2,"contour","en")\nrsm_report_tables(f,"fit",language="en")'),
('06 · Flexible prediction','Use nested validation grouped by setting; regularization is not inference.','rsm_regularized_cv(d,"y",c("N","P"),\n  methods=c("ols","ridge","lasso"))')],
'cheat_note':'Before recommending: verify units, region, block, independent errors, interval availability and external validation. This is a call reference, not a complete script. See vignettes 01, 02, 04, 09, 10 and 11. R has not been run for this version.',
'info_title':'From question to experimental optimum','info_lead':'A decision workflow with stopping points for defensible analysis.',
'steps':[('Define the problem','Response, experimental unit, factors, bounds and decision criteria.'),('Audit the design','Full rank? Replicates? Compare precision over the same region. If inadequate, revise the design.'),('Fit and diagnose','Hierarchical quadratic; consider GLM for counts or nonlinear models for saturation. Check residuals and lack of fit.'),('Validate prediction','Group repeated settings; for regularization, fit transformations and select hyperparameters on training data only.'),('Optimize and quantify uncertainty','Distinguish technical, economic and Pareto trade-offs; declare box or hull, constraints and bootstrap failures.'),('Confirm and report','Independent confirmation experiment; figures with units and observed data; editable tables and session record.')],
'info_note':'Stopping points: rank deficiency, systematic errors, unsupported extrapolation, nonconvergence or inadequate coverage. Grid results are not continuous guarantees. This diagram describes a methodological workflow, not executed results.',
'manual_title':'Practical manual · agronomic analysis','manual_lead':'A simulated experiment from modeling to publication. Teaching material for version 0.99.0.9002.',
'headings':['Planning and fitting','Diagnostics and prediction','Optima and uncertainty','Multiple-response decisions','Figures, exports and validation'],
'lead1':'Consider 25 N × P fertilizer settings with two hypothetical independent plots per setting. Rates are in kg/ha; a is yield in t/ha and b is a dimensionless quality index. The design is not a real field trial; values and prices are illustrative. Generated row order is not field randomization.',
'plan':'Before collecting data, compare CCD, CCF, CCI and BBD with region, model order and budget declared. Use <code>rsm_classical_design()</code>, <code>rsm_design_criteria()</code> and <code>rsm_design_dispersion()</code>. D and A can be information or loss; check the direction of the metric. For fixed blocks, add a block column and specify a level for predictions and decisions.',
'math':'Second-order model (Lenth, 2009):',
'fitnote':'The current Gaussian polynomial API supports 2 or 3 factors. Automatic coding uses the center and scale of the declared region. Regularized prediction supports 2 to 4 factors, without automatically extending decision modules.',
'diag':'Pure error comes from replicated settings; lack of fit compares the model with a more flexible reference. Conventional tests require model assumptions including independence and homoscedasticity. Investigate influential observations without automatic deletion. With fixed blocks, the reference may include block-by-setting interaction.',
'cv':'Group identical settings across folds to avoid replicate leakage. A confidence interval for prediction refers to the fitted mean, not a new plot. When selecting terms, retain hierarchy and perform selection within training data; conventional inference after selection does not account for model search.',
'branch':'For counts with comparable exposure, consider <code>rsm_glm_fit()</code> and dispersion. For saturation, use <code>rsm_nonlinear_fit()</code> with justified model and starting values; assess identifiability and convergence. See vignette 03.',
'geometry':'A stationary point has zero gradient; eigenvalues classify curvature on the analysis scale. A saddle or external point is not an operational maximum. Face and vertex search returns extrema over the declared box; it does not certify the optimum over the observed convex hull.',
'economy':'With price p per t, costs c per kg and reference x₀, predicted margin is pŷ(x) minus incremental and fixed costs. Code prices are hypothetical. Compare scenarios with <code>rsm_economic_sensitivity()</code>. Confirm a decision in a new experiment.',
'boot':'B = 99 is illustrative only. Residual resampling assumes exchangeable homoscedastic errors; the parametric method adds normality. Pairs change the design and are disabled with fixed blocks in this API. BCa requires a justified regular custom statistic and iid pairs. Report valid replicates, failures and boundary mass. Marginal intervals are not simultaneous and nominal coverage is not guaranteed (Wan et al., 2016).',
'multi':'Goals and limits express hypothetical preferences, not confidence limits. A Pareto solution is nondominated among evaluated feasible candidates; two-axis projections must preserve original membership. Overall desirability weights active responses (Derringer and Suich, 1980).',
'joint':'The hull restricts search support; the grid is discrete. For joint uncertainty, <code>rsm_bootstrap_many()</code> resamples aligned error vectors. Check common samples, covariance and complete replicates; intervals remain marginal. Compare preferences via <code>rsm_multi_sensitivity()</code>. See vignette 09.',
'output':'ggplot2 ≥ 3.4.0 is required for static plots; plotly for volumes and isosurfaces. Table exporters use optional dependencies. Excel retains raw data on a separate sheet; Word needs officer and flextable; LaTeX produces a fragment. Static 3D export is pending. Use <code>language="pt"</code> for Portuguese.',
'reg':'Ridge, LASSO and ANN-L1 are predictive alternatives; standardize within folds and tune in nested grouped validation. The network is not an exact reproduction of Aftab et al. (2026). Bootstrap inference and certified optimization are not available for the new regularized API. ADEMP studies should retain seeds, failures and Monte Carlo error (Morris et al., 2019).',
'final':'Status: materials are static and code is prepared, not executed in R. Exporters, vignettes, Shiny, testthat and R CMD check are still pending. Earlier independent pilots found below-nominal coverage in several settings. Do not use simulated results as agronomic advice.'}}
refs=[('Lenth (2009)','Response-Surface Methods in R, Using rsm','10.18637/jss.v032.i07'),('Wan et al. (2016)','Confidence sets for optimal factor levels of a response surface','10.1111/biom.12500'),('Derringer & Suich (1980)','Simultaneous Optimization of Several Response Variables','10.1080/00224065.1980.11980968'),('Morris et al. (2019)','Using simulation studies to evaluate statistical methods','10.1002/sim.8086'),('Aftab et al. (2026)','Novel Response Surface Designs and LASSO-Regularized Neural Network Models for Robust Optimization With Limited Data','10.1002/qre.70325')]
for lang,t in texts.items():
 pt=lang=='pt'; k='Consulta rápida' if pt else 'Quick reference'; groups=t['cheat_groups']; cols=[''.join(group(*g) for g in groups[:3]),''.join(group(*g) for g in groups[3:])]; body='<div class="twocol tight">'+''.join('<div class="col">'+c+'</div>' for c in cols)+'</div>'+note(t['cheat_note']); emit('cheatsheet_'+lang,lang,t['cheat_title'],page(k,t['cheat_title'],body,t['cheat_lead']))
 steps='<div class="steps">'+ '<div class="arrow">↓</div>'.join(f'<div class="step"><span class="num">{i:02}</span><div class="stepbody"><strong>{a}</strong><br>{b}</div></div>' for i,(a,b) in enumerate(t['steps'],1))+'</div>'; emit('infografico_'+lang,lang,t['info_title'],page('Fluxo metodológico' if pt else 'Methodological workflow',t['info_title'],steps+note(t['info_note']),t['info_lead']))
 k='Manual / ' if pt else 'Manual / '; hd=t['headings']; formula='<div class="formula">ŷ = β₀ + Σ βᵢxᵢ + Σ βᵢᵢxᵢ² + Σ<sub>i&lt;j</sub> βᵢⱼxᵢxⱼ</div>'
 # Five logical sections plus references and code continuation, with controlled page breaks.
 b1=p(t['lead1'])+h('Delineamento' if pt else 'Design')+p(t['plan'])+p(t['math'])+formula+code(setup)+note(t['fitnote'])
 checks=([('Exercício de interpretação','Compare o erro de validação com o erro de treinamento. Uma diferença grande pode indicar sobreajuste ou suporte insuficiente. Registre as partições com falha.'),('Exercício de interpretação','Compare as doses técnica e econômica, e varie o preço de 800 a 1200 por t. Descreva se a solução se desloca para uma face da caixa.'),('Exercício de interpretação','Compare pesos iguais e maior importância para a produtividade. Verifique a perda em qualidade e a viabilidade dos candidatos. Não atribua letras de comparação aos pontos Pareto.'),('Checklist de publicação','Informe escala e unidade dos eixos, região, bloco, modelo e método de incerteza na legenda. Verifique o PDF e as planilhas antes de enviar um manuscrito.')] if pt else [('Interpretation exercise','Compare validation error with training error. A large difference may indicate overfitting or inadequate support. Record failed folds.'),('Interpretation exercise','Compare technical and economic rates and vary output price from 800 to 1200 per t. Describe whether the solution moves to a box face.'),('Interpretation exercise','Compare equal weights with greater importance for yield. Check the quality loss and candidate feasibility. Do not assign comparison letters to Pareto points.'),('Publication checklist','Report axis scale and units, region, block, model and uncertainty method in the caption. Inspect the PDF and spreadsheets before submission.')])
 b2=p(t['diag'])+code(audit)+h('Validação agrupada' if pt else 'Grouped validation')+p(t['cv'])+h('Outras famílias' if pt else 'Other model families')+p(t['branch'])
 b3=p(t['geometry'])+h('Margem econômica' if pt else 'Economic margin')+p(t['economy'])+code(geometry)+note(t['boot'])
 b4=p(t['multi'])+code(multi)+h('Dependência e suporte' if pt else 'Dependence and support')+p(t['joint'])
 oc=outputs if pt else outputs.replace("language='pt'","language='en'").replace("'contour','pt'","'contour','en'")
 b5=p(t['output'])+code(oc)+p('Para três fatores, use <code>rsm_surface3d_data()</code> e <code>rsm_plot_surface3d()</code>. Cortes usam níveis fixos; volumes e isosuperfícies usam a caixa completa.' if pt else 'For three factors, use <code>rsm_surface3d_data()</code> and <code>rsm_plot_surface3d()</code>. Slices fix factor levels; volumes and isosurfaces use the full box.')
 b2+=group(*checks[0]); b3+=group(*checks[1]); b4+=group(*checks[2]); b5+=group(*checks[3])
 b6=p(t['reg'])+code(regular)+note(t['final'])+h('Referências selecionadas' if pt else 'Selected references')+''.join(f'<p class="ref">{escape(a)}. {escape(b)}. DOI: <a href="https://doi.org/{c}">{c}</a>.</p>' for a,b,c in refs)
 pages=page(k+'01',t['manual_title'],h(hd[0])+b1,t['manual_lead'])+''.join(page(k+f'{i:02}',title,body) for i,(title,body) in enumerate(zip(hd[1:]+['Metamodelos e referências' if pt else 'Metamodels and references'],[b2,b3,b4,b5,b6]),2))
 emit('manual_'+lang,lang,t['manual_title'],pages)
# Exact runnable examples from the Portuguese manual, independent of rendering.
(out/'exemplo_manual.R').write_text('# rsmFlow '+V+'; simulated data; R runtime not validated.\n'+ '\n\n'.join([setup,audit,geometry,multi,outputs,regular])+'\n',encoding='utf-8')
