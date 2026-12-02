# Libraries ####
library(shiny)
library(bslib)
library(shinyWidgets) 
library(ggplot2)
library(scales)
library(glue)
library(bsicons)

# My functions ####
p_Soli <- function(Pop, S_Elig, N_Soli_DMP, N_DMP_Year = 1, LE, AE, R_Pop_Cha = 0){
  N_Soli_Year <- N_Soli_DMP * N_DMP_Year
  T_Elig <- LE - AE
  p_not_selected_all_years <- 1
  
  for(t in 0:(T_Elig - 1)){
     Pop_t <- Pop * (1 + R_Pop_Cha)^t
     p_year <- N_Soli_Year / (Pop_t * S_Elig)
     p_year <- pmin(p_year, 1)  # Cap at 1
     p_not_selected_all_years <- p_not_selected_all_years * (1 - p_year)
  }
  
  p_Soli_LT <- 1 - p_not_selected_all_years
  return(p_Soli_LT)
}

p_Sele <- function(Pop, S_Elig, S_Acc_G, N_Sele_DMP, N_DMP_Year = 1, R_Samp_G = 1, LE, AE, R_Pop_Cha = 0){
  N_Sele_Year <- N_Sele_DMP * N_DMP_Year
  T_Elig <- LE - AE
  p_not_selected_all_years <- 1
  
  for(t in 0:(T_Elig - 1)){
     Pop_t <- Pop * (1 + R_Pop_Cha)^t
     p_year <- N_Sele_Year / (Pop_t * S_Elig * S_Acc_G) * R_Samp_G
     p_year <- pmin(p_year, 1)  # Cap at 1
     p_not_selected_all_years <- p_not_selected_all_years * (1 - p_year)
  }
  
  p_Sele_LT <- 1 - p_not_selected_all_years
  return(p_Sele_LT)
}

s_Exhaust <- function(Pop, S_Elig, S_Ever, N_Sele_DMP, N_DMP_Year = 1, LE, AE, T_Pause, N_MaxPart_LT, R_Samp_G = 1, R_Pop_Cha = 0){
  N_Sele_Year <- N_Sele_DMP * N_DMP_Year
  N_Part_LT <- min(floor((LE - AE) / T_Pause), N_MaxPart_LT)
  Pop_T <- Pop * (1 + R_Pop_Cha)^(0:((LE-AE) - 1))
  Pop_T_Avg <- mean(Pop_T)
  s_Exhaust <- ((N_Sele_Year*(LE-AE))/(Pop_T_Avg * S_Elig * S_Ever * N_Part_LT)) * R_Samp_G
  return(s_Exhaust)
}

max_DMP_year <- function(Pop, S_Elig, S_Ever, N_Sele_DMP, LE, AE, T_Pause, N_MaxPart_LT, R_Samp_G = 1, R_Pop_Cha = 0, S_Exhaust){
  N_Part_LT <- min(floor((LE - AE) / T_Pause), N_MaxPart_LT)
  Pop_T <- Pop * (1 + R_Pop_Cha)^(0:((LE-AE) - 1))
  Pop_T_Avg <- mean(Pop_T)
  Max_N_DMP_Year <- (Pop_T_Avg * S_Elig * S_Ever * N_Part_LT * S_Exhaust)/((LE-AE)*N_Sele_DMP*R_Samp_G)
  return(Max_N_DMP_Year)
}

min_year_wait <- function(Pop, S_Elig, S_Ever, N_Sele_DMP, LE, AE, T_Pause, N_MaxPart_LT, R_Samp_G = 1, R_Pop_Cha = 0, S_Exhaust){
  N_Part_LT <- min(floor((LE - AE) / T_Pause), N_MaxPart_LT)
  Pop_T <- Pop * (1 + R_Pop_Cha)^(0:((LE-AE) - 1))
  Pop_T_Avg <- mean(Pop_T)
  N_Year_Pause_DMP <- ((LE-AE)*N_Sele_DMP*R_Samp_G)/(Pop_T_Avg * S_Elig * S_Ever * N_Part_LT * S_Exhaust)
  return(N_Year_Pause_DMP)
}

format_wait_time <- function(n_years){
  total_months <- ceiling(n_years * 12)
  years <- total_months %/% 12
  months <- total_months %% 12
  pluralize <- function(value, unit){
                       if(value == 1) paste("1", unit) else paste(value, paste0(unit, "s"))
  }
  if(n_years < 1/12){return("< 1 month")}
  if(months == 0 && years > 0){return(pluralize(years, "year"))}
  if(years == 0){return(pluralize(months, "month"))}
  paste(pluralize(years, "year"), "and", pluralize(months, "month"))
}

make_stripe_raster <- function(size = 300, n_stripes = 6, angle = 45, color = "white"){
  ang <- angle * pi / 180
  idx <- seq(0, 1, length.out = size)
  grid_xy <- expand.grid(x = idx, y = idx)
  proj <- grid_xy$x * cos(ang) + grid_xy$y * sin(ang)
  is_stripe <- (proj * n_stripes) %% 1 < 0.5
  rgb_col <- grDevices::col2rgb(color) / 255
  px <- ifelse(is_stripe,
               grDevices::rgb(rgb_col[1], rgb_col[2], rgb_col[3], alpha = 1),
               grDevices::rgb(0, 0, 0, alpha = 0))
  matrix(px, nrow = size, ncol = size)
}

stripe_pattern <- make_stripe_raster()

about_paragraph <- function(icon, text){
  div(style = "display:flex; align-items:center; margin-bottom:15px;",
      bs_icon(icon, size = "35px", class = "me-4", style = "flex-shrink:0;"),
      div(style = "flex:1;", HTML(text)))
}

myblue <- function(text){
  tags$span(text, style = "color: #0B1C3D; font-weight: bold;")
}

my3col <- c("#AD3021", "#E2A13A", "#428F77")
my4col <- c("#3D8AB6", my3col)


# My data and objects ####

## Demographic data

### setwd() setwd("~/Documents/Arbeit/FWO project/6 Sortition and scale effects/SSE_Shiny")
### Load data pop_pr <- read_excel("pop_pr.xlsx")
### Manual input here to facilitate review with single script

pop_pr <- read.csv(text = "
  Country;Life.exp_2023;Pop.share.16P_2020;Pop.share.18P_2020;R_Pop_Cha
  Afghanistan;66.035;53.3469571856485;48.6309189190739;2.28226670553733
  Albania;79.602;80.980295287029;78.3219262194712;-0.901581003219742
  Algeria;76.261;67.673562547246;64.9305445102504;1.01152050854476
  American Samoa;72.852;68.1668374831695;63.9737947388517;-0.934576535463183
  Andorra;84.041;85.5582837942621;83.4879813905402;0.201422996426071
  Angola;64.617;52.7704159608111;48.6369997882284;2.69556825489203
  Antigua and Barbuda;77.598;79.5314983777192;76.7431352481327;0.114540247280193
  Argentina;77.395;74.7551782711816;71.6917797223467;0.222572037810087
  Armenia;77.4658536585366;79.1417693736282;76.8872868478811;-0.481150181108425
  Aruba;76.353;80.6298175656386;78.0512400195235;-0.30884059440528
  Australia;83.0512195121951;80.203209076539;77.9189296309974;0.822921577455937
  Austria;81.5414634146342;84.6310485390379;82.6892279617587;-0.0827612991186832
  Azerbaijan;74.429;74.979637121164;72.4070780485045;0.301353272214899
  Bahamas, The;74.552;79.1088078451383;76.3371418899973;0.231233828001143
  Bahrain;81.284;78.7900657789274;76.4652520982146;1.18867060558632
  Bangladesh;74.672;68.6545334417203;64.5230604183246;0.855312307381606
  Barbados;76.178;80.6702567998353;78.0621445661666;-0.213334200668247
  Belarus;74.1837804878049;82.0651587556098;80.2204051790457;-0.74132825277301
  Belgium;82.3975609756098;82.077125621089;79.8872029926671;0.104171156833344
  Belize;73.566;69.123645128604;65.1425749465216;0.934655941953189
  Benin;60.774;55.1171335275007;50.8715304293311;2.10734858716803
  Bermuda;82.309;84.5205181572489;82.4989904010438;-0.408791156553234
  Bhutan;72.975;74.7693524466043;70.9877585369465;0.454962366107692
  Bolivia;68.581;67.0220726472815;63.1566872165303;1.03859097940486
  Bosnia and Herzegovina;77.85;85.3812070199303;83.243027639695;-0.980265080367337
  Botswana;69.163;65.0183820576915;60.8418424494081;1.25301235378394
  Brazil;75.848;77.7682827044281;74.7869144992715;0.138227049021089
  British Virgin Islands;77.276;81.7328665679278;79.411606301333;0.276326451032505
  Brunei Darussalam;75.327;76.8938140919616;73.7800734906259;0.499587087039899
  Bulgaria;75.7073170731707;83.7374990382701;81.8320908190519;-0.808384861729838
  Burkina Faso;61.092;53.6200624898446;49.2068487417063;1.85720052360032
  Burundi;63.651;50.7307302602608;46.5319826304688;2.18512907422386
  Cabo Verde;76.059;69.7550317770882;66.2323506496282;0.318129608029749
  Cambodia;70.668;67.0049948958098;63.3958953868811;0.907388572558121
  Cameroon;63.7;55.1860475461835;50.8989926883663;2.25010854017349
  Canada;81.6465853658537;83.0060795235422;80.8592001112425;0.680110905903808
  Cayman Islands;80.358;82.5643526876711;80.7356880787374;1.39118926401907
  Central African Republic;57.408;48.4500742843911;43.394229690361;2.52359639078719
  Chad;55.069;49.6931524819708;45.3631849975259;2.74898172656513
  Channel Islands;81.1;84.0545011579992;82.0549222486239;0.026586378901472
  Chile;81.167;80.3589677854467;77.8230453494942;0.159670637989873
  China;77.953;80.7199144993268;78.4917207497697;-0.423379011709579
  Colombia;77.725;76.7344890421384;73.4299766993863;0.533094097027753
  Comoros;66.777;59.5903825033067;55.4091250780702;1.64201774814645
  Congo, Dem. Rep.;61.895;51.7413381965067;47.5421210030653;2.7757564077127
  Congo, Rep.;65.772;56.0821955812405;52.0410440775617;2.18621582152831
  Costa Rica;80.799;77.8291407777019;74.9534793179615;0.20552257107509
  Cote d'Ivoire;61.944;55.6944559290779;51.6438772920317;2.21227344078687
  Croatia;78.4731707317073;84.3748515024503;82.4095742533735;-0.648439509089305
  Cuba;78.085;83.0912791416593;80.7672922672278;-0.58165991407777
  Curacao;76.8;79.1383505327628;76.2331635978754;-0.176819525899108
  Cyprus;81.648;83.0719901831219;81.0770921338272;0.49124471384232
  Czechia;79.8780487804878;83.2727074896676;81.4581666722441;-0.2248712669919
  Denmark;81.8536585365854;82.5301591177699;80.2015432304124;0.139942142607152
  Djibouti;65.987;66.8669493335071;62.5884917317235;1.09126182245631
  Dominica;71.132;79.8107232178533;77.1735752445503;-0.223186514756346
  Dominican Republic;73.72;70.5365996566227;66.9326281078822;0.554916084442159
  Ecuador;77.392;71.8132840611271;68.2230802177012;0.654210851783965
  Egypt, Arab Rep.;71.633;64.658790031652;61.0141150276699;1.31212108527343
  El Salvador;72.099;71.8438240465859;68.0537134826478;0.221897926208836
  Equatorial Guinea;63.707;60.1665163580096;56.5859078060296;2.03761721392044
  Eritrea;68.624;57.0122302295982;52.1661844314856;1.84515390888795
  Estonia;78.490243902439;82.5348884787164;80.616642673081;-0.379370120261657
  Eswatini;64.123;63.1332012552726;58.8839124394561;0.778914036703116
  Ethiopia;67.315;57.1471270237036;52.5183132791089;2.1486453232334
  Faroe Islands;83.1439024390244;77.8035649742234;75.0432781022314;0.565696113559833
  Fiji;67.316;69.9330464729175;66.508645704799;0.297550530839796
  Finland;81.6853658536585;83.2456859454751;81.0962135568889;-0.118592552730457
  France;82.9292682926829;81.7978380828362;79.4178002402623;0.0967587964007199
  French Polynesia;84.07;77.1268118148054;74.0271624482019;0.0655247814504767
  Gabon;68.337;61.2777223547161;57.6227352909897;1.899639240873
  Gambia, The;65.86;55.670534194209;51.3303677298028;1.80439061692124
  Georgia;74.496;77.454713171781;75.2345599288262;-0.181593865484653
  Germany;80.5414634146342;85.2521536240283;83.4046741766329;-0.262885374538624
  Ghana;65.498;60.6424307797378;56.5293306918641;1.54785523829739
  Gibraltar;83.553;80.6526967627789;78.2627926906809;1.07123654995585
  Greece;81.5365853658537;84.8229099903642;82.7862881859578;-0.525405052612515
  Greenland;71.549756097561;77.9738144659109;75.5237993861657;-0.676049063007977
  Grenada;75.205;77.6506132833653;74.8162728530784;-0.0899248155267318
  Guam;77.209;72.699157611712;69.772690832398;0.555193165982981
  Guatemala;72.602;64.0051505632348;59.6369544270215;1.17892201620942
  Guinea;60.74;55.5721995578103;51.2102556669818;1.88362056724978
  Guinea-Bissau;64.085;57.1866703423064;52.8281812289054;1.80039491432811
  Guyana;70.18;68.7769743189004;65.2111938237556;0.50998229240633
  Haiti;64.936;65.3418340411574;61.2802529881229;0.899908371784264
  Honduras;72.884;65.7091655434383;61.4800674727559;1.28588007233064
  Hong Kong SAR, China;85.2473170731707;87.9975070177784;86.5891257853228;-0.70274953614119
  Hungary;76.7707317073171;84.3191851356182;82.3392037097875;-0.381973654428325
  Iceland;82.6073170731707;80.0323634309603;77.634031266458;0.610080090876552
  India;72.003;71.8021290897802;68.0588687782097;0.602504473568799
  Indonesia;71.146;72.5064340223865;69.2718149752496;0.516156946432411
  Iran, Islamic Rep.;77.654;74.8710301988489;72.2615242085288;0.499341624443916
  Iraq;72.324;59.3583112883861;55.2050064339232;1.80012358830766
  Ireland;82.8609756097561;78.8353165347388;76.2489664659754;0.604244501656614
  Isle of Man;80.999;83.7927055576703;81.6770555767035;-0.250490583506746
  Israel;83.1951219512195;71.6866718755087;68.6160486592658;1.35783862856325
  Italy;83.7;86.1110488155298;84.1903252806822;-0.504613191523962
  Jamaica;71.479;77.7714582658451;74.3993706237135;-0.473659635475354
  Japan;84.0412195121951;86.8806939593382;85.0269346829187;-0.611931382770103
  Jordan;77.814;65.1964321411387;61.3860657134853;1.37510593507464
  Kazakhstan;74.402;69.3348751575612;66.6799737420733;1.03638952581337
  Kenya;63.646;58.3439610302587;53.8049510532269;1.58085921241886
  Kiribati;66.473;63.0330137431701;59.6095131602947;1.24213673875999
  Korea, Dem. People's Rep.;73.642;79.650361535323;76.9649673603529;-0.0448239439486575
  Korea, Rep.;83.4292682926829;87.0185228909065;85.1762219863212;-0.512284113260575
  Kosovo;78.033;76.1891594619672;72.6177568261001;-0.636559825659611
  Kuwait;83.1878048780488;78.1847101550883;75.9023600158809;1.24133530783739
  Kyrgyz Republic;72.2487804878049;65.7690829061237;62.6185815232549;1.21646499997003
  Lao PDR;68.964;66.4157092876327;62.5067361706536;0.950440550516451
  Latvia;75.6780487804878;83.0155137022882;81.1054913865092;-0.775382351600473
  Lebanon;77.817;70.2393799941709;66.6798073371939;0.685396970821928
  Lesotho;57.375;62.052433056451;57.8045754244592;0.977195343480308
  Liberia;62.163;56.2747610770288;51.8596696393391;1.84461087036629
  Libya;69.339;68.6630097174056;65.0617658417926;0.915480459875551
  Liechtenstein;84.8414634146342;84.4515565152567;82.4978792318963;0.362842574683198
  Lithuania;76.9878048780488;84.0642634472555;82.2581127246991;-0.705444378478404
  Luxembourg;83.3585365853659;82.9848085162408;80.9222913649493;0.747864290620481
  Macao SAR, China;83.1804878048781;84.9521447330026;83.4093230230522;-0.326567640875808
  Madagascar;63.632;57.3529310182141;52.981117414386;2.0476569785423
  Malawi;67.353;54.40780657696;49.7706319397347;2.18518242742427
  Malaysia;76.657;74.3255208580767;70.8016492867803;0.896147662943059
  Maldives;81.041;77.6038700066518;75.2981370912813;0.538856558129219
  Mali;60.439;50.2808002234152;45.8025058308444;2.54530579840864
  Malta;83.5073170731707;85.7701410308638;84.0812624881181;0.279284334267627
  Marshall Islands;66.945;62.9911487847141;58.4812438533227;-1.74359980715344
  Mauritania;68.484;53.9138450622384;49.6402058984842;2.4163412577181
  Mauritius;73.4121951219512;81.9500416267119;78.9535897707292;-0.430336749123261
  Mexico;75.069;72.243667922002;68.687849595471;0.538049254854722
  Micronesia, Fed. Sts.;67.198;65.0406614014209;60.7784269176674;0.436756388576498
  Moldova;71.198;75.3890699889569;72.8889087065913;-1.28650748273259
  Monaco;86.372;86.4533508541393;84.880420499343;-0.115174957995856
  Mongolia;72.1224390243902;66.2129072939321;63.6360289299965;1.04657044110428
  Montenegro;77.5878048780488;80.9593992882108;78.545380551876;-0.635773244048032
  Morocco;75.313;71.3166497959994;68.0396251847245;0.57422212239826
  Mozambique;63.611;52.5197192097321;48.1070526702324;2.4445416777477
  Myanmar;66.889;73.1653200487199;69.7089560118636;0.335653618418896
  Namibia;67.385;60.915774259536;57.1823046495077;1.69066329899945
  Nauru;62.109;60.0876062870394;56.5361161212746;1.01391574935019
  Nepal;70.354;67.7743370686502;63.4524780182841;0.598198951866302
  Netherlands;81.9146341463415;83.0687842215406;80.6931571252473;0.206599339664959
  New Caledonia;78.766;76.1888759078881;73.1354864590958;0.605345797155654
  New Zealand;83.0048780487805;79.8299673883148;77.3614494518879;0.458339247045947
  Nicaragua;74.947;67.6145692170631;63.7766369593194;0.964606325469219
  Niger;61.183;49.5776282377152;45.0686943074752;2.68494382663167
  Nigeria;54.462;54.8571137818576;50.453323977777;1.74125599746091
  North Macedonia;75.3160975609756;81.5184761362926;79.1763642946269;-0.74508824413092
  Northern Mariana Islands;78.808;74.7433092072042;71.3968607978455;-0.351455557067704
  Norway;83.1121951219512;81.6123320584258;79.27088609948;0.271460676718172
  Oman;80.031;73.2814858694212;71.0659509558547;1.84520153472081
  Pakistan;67.649;59.9899151387582;55.7502294046785;1.54154338431463
  Palau;69.269;79.4711106115108;76.998089028777;-0.454790274744554
  Panama;79.594;71.9289486476597;68.6033297300118;0.908043366317002
  Papua New Guinea;66.134;63.2226679459717;59.1440528310329;1.40246205917067
  Paraguay;73.844;69.0944251430894;65.5769102927902;0.900094308444666
  Peru;77.74;72.7441631990227;69.3263326040996;0.708386710774844
  Philippines;69.833;67.3435378994298;63.4563132692722;0.606493779021244
  Poland;78.5073170731707;83.2816554797201;81.4202545021893;-0.618927681815995
  Portugal;82.2804878048781;85.5485258395073;83.4794297529562;-0.115957509795928
  Puerto Rico (US);81.69;85.4711587980217;83.0672326524642;-0.98056363800042
  Qatar;82.368;83.8248367659838;82.4794713809004;1.1328041947031
  Romania;76.6073170731707;82.6772193457131;80.5527361440936;-0.604651756560881
  Russian Federation;73.2546341463415;81.1671936194385;79.1305717145195;-0.199449383162642
  Rwanda;67.785;58.4250132616839;53.8589376248915;1.85945096478755
  Samoa;71.698;59.3946985996301;55.6767353640584;0.844027123763547
  San Marino;85.706;85.6384814495254;83.6468219729652;-0.0655213966694101
  Sao Tome and Principe;69.718;57.6461931151839;53.1204727849702;1.74271925816316
  Saudi Arabia;78.732;73.5726507970364;70.902942428352;1.49082178266728
  Senegal;68.683;57.3589754234548;52.9217231605592;1.99480949261452
  Serbia;76.2209756097561;84.7154407674247;82.6636228994803;-0.810562586269792
  Seychelles;74.9585365853659;73.3445390099734;70.355568645772;0.958456225695925
  Sierra Leone;61.786;57.9062864373316;53.4418578669502;1.65526796459541
  Singapore;82.8951219512195;86.9146983005227;84.3369199833902;0.300042641341269
  Sint Maarten (Dutch part);76.371;81.5084861490441;79.2662407335154;0.730628630687002
  Slovak Republic;78.0170731707317;83.1637547773542;81.2588400401771;-0.387797850797467
  Slovenia;81.9780487804878;83.9546018181913;82.1849735947021;-0.208294786313856
  Solomon Islands;70.528;59.4267546722758;55.2319146592738;1.8991168807559
  Somalia;58.816;50.6126558754866;46.1282619363384;2.71624200863563
  South Africa;66.139;71.3216674886015;68.1222589316625;0.897389513090574
  South Sudan;57.617;54.9739135522874;50.0575596484992;1.81321480507333
  Spain;83.8829268292683;84.6671551579681;82.6325157586376;-0.154356964908442
  Sri Lanka;77.483;74.327138555591;71.0906451024226;0.217327594677807
  St. Kitts and Nevis;72.145;79.6383614252187;77.0076808192874;-0.19163294783674
  St. Lucia;72.697;79.8347826086956;76.875175315568;-0.117336983268745
  St. Martin (French part);80.224;79.2172654627824;76.4817844333983;-1.73620147938042
  St. Vincent and the Grenadines;71.23;76.3508683808898;73.4641539323455;-0.504849055072443
  Sudan;66.331;56.2514160576822;51.7727968215592;2.01817278396144
  Suriname;73.631;71.3982300017801;67.7940511205797;0.605586665187174
  Sweden;83.309756097561;81.1294591692309;78.8962260087032;0.264380752662219
  Switzerland;84.0560975609756;83.9808318130455;82.0686610944197;0.264333594949839
  Syrian Arab Republic;72.12;62.9346739049311;58.0260205633131;1.97002147428817
  Tajikistan;71.79;61.8153848836482;58.3655868979446;1.57374687360254
  Tanzania;66.995;54.271730321446;49.822457713028;2.5458256454884
  Thailand;76.412;82.5941901203498;80.0468036089258;-0.253801657763397
  Timor-Leste;67.689;61.5537614258254;56.7893590980149;1.1868968275494
  Togo;62.739;57.0960711533936;52.9514159626839;1.97409309680148
  Tonga;72.895;61.9460947551654;57.484579580716;-0.0160885871644312
  Trinidad and Tobago;73.49;78.3355100696921;75.6400885328065;-0.235721452783999
  Tunisia;76.508;73.5159395015407;70.7841920244743;0.311516847834059
  Turkiye;77.156;74.9990777682423;71.9435344717999;0.215936707705011
  Turkmenistan;70.073;67.3642486408461;64.5296084324521;1.09650745612524
  Turks and Caicos Islands;78.008;82.2489073131167;80.0083359617898;0.463290576003184
  Tuvalu;67.105;66.5160111549187;62.9483604192711;-0.204017997684702
  Uganda;68.252;52.2607307368677;47.4353991456763;2.20116098058514
  Ukraine;73.422;83.770794028847;81.9621867173095;-1.10748442433236
  United Arab Emirates;82.909;82.4832694006768;80.7882118974522;1.5673173277734
  United Kingdom;81.2380975609756;80.7276174637421;78.5096405669424;0.391928633846672
  United States;78.3853658536585;79.8357804318095;77.1711574891099;0.395727538462665
  Uruguay;78.138;78.7888853322538;75.9579672418216;-0.144821911957782
  Uzbekistan;72.388;68.7523409792519;65.7912754018207;1.48142633308765
  Vanuatu;71.477;59.0462694657664;55.3707780952827;1.95606379833642
  Venezuela, RB;72.514;70.2362938336864;66.5294377455103;0.297452590886826
  Viet Nam;74.588;74.2052689851408;71.4529364337844;0.383353328158353
  Virgin Islands (U.S.);80.519512195122;85.4370119484429;83.530435600715;-0.601185750667621
  West Bank and Gaza;65.17;56.2516486168066;51.9251264087021;1.75430517967359
  Global averages;73.3297162833404;72.4395804300636;69.2426976024719;0.681309193923574
  Yemen, Rep.;69.295;56.433015949168;52.1702697475289;2.27580798072549
  Zambia;66.349;54.3064404720087;49.8627579731676;2.33421938690734
  Zimbabwe;62.775;55.4365047265105;50.8079500541255;1.71579017292827",
sep = ";", stringsAsFactors = FALSE)

ctry_list <- c("Global averages", "Manual input", "--", pop_pr$Country[pop_pr$Country != "Global averages"])

# About page ####
about_page <- tabPanel(
  title = "About",
  value = "about_tab",
  titlePanel(strong("About")),
  br(),
  about_paragraph("journal-bookmark-fill",
    'This <a href="https://shiny.posit.co/" target="_blank">Shiny-R</a> application aims at rendering accessible to a broader
    audience the calculation of sortition likelihoods and exhaustion limits of institutionalized mini-publics in
    political entities depending on their population size. It follows from a scientific article published in <a href="https://doi.org/10.1007/s11135-026-03186-y" target="_blank">Quality & Quantity</a>. The author-version of this article can be
    accessed openly on <a href="https://www.researchgate.net/publication/418689154_Efficacy_vs_diversity_sortition_and_populational_scale_effects_in_institutionalized_citizen_deliberation" target="_blank">ResearchGate</a>. The research was funded by the Research Foundation Flanders (FWO, grant n°1274924N).'
  ), 
  
  about_paragraph("globe2",
    'The default demographic data (life expectancy, share of eligible citizens and population growth) that are proposed by country 
    were compiled based on:
    <ul style="margin-bottom:0;">
      <li>World Bank. (2023). Life expectancy at birth, total (years). World Bank Group. Retrieved on 25th July 2025 from
      <a href="https://data.worldbank.org/indicator/SP.DYN.LE00.IN" target="_blank">https://data.worldbank.org/indicator/SP.DYN.LE00.IN</a>. </li>
      <li>World Bank. (2025). Population estimates and projections. World Bank Group. Retrieved on 25th July 2025 from
      <a href="https://databank.worldbank.org/source/population-estimates-and-projections" target="_blank">https://databank.worldbank.org/source/population-estimates-and-projections</a>.</li>
    </ul>'
  ),
  
  about_paragraph("badge-cc",
    'This application is licensed under <a href="https://creativecommons.org/licenses/by-nc-sa/4.0" target="_blank">CC BY-NC-SA 4.0</a>. To cite it: 
    Niessen, C. (2026). Efficacy vs. diversity: sortition and populational scale effects in institutionalised citizen deliberation. Quality & Quantity, online first.'
  ),
  
  about_paragraph("code",
    'The code of this application can be accessed on <a href="https://github.com/niessenc/shiny-app_sortition-populational-scale" target="_blank">GitHub</a>.'
  ),
  
  about_paragraph("arrow-clockwise",
    'Last update: 2nd December 2026.'
  ),
)


# Icons used on the main page sources (CC BY-3.0): 'lottery' created by iconfield from Noun Project; 'population' created by lela sar from Noun Project; 'institution' created by Sien from Noun project

# Main page ####
main_page <- tabPanel(

  # Titles
  title = "Sortition and scale effects",
  titlePanel(strong(myblue("Sortition and populational scale effects in institutionalised citizen deliberation"))),
  
  # Intro text
  br(),
  strong(myblue("Efficacy vs. diversity")), br(),
  "The repeated sortition of citizens for deliberative mini-publics comes with a trade-off that operates in function of population size:
  the more people are eligible for the sortition in your polity, the lower will be your likelihood to be selected as an
  individual, but at the higher will be the diversity from which the sortition can draw. I have described this in a
  scientific article as the trade-off between citizen 'efficacy' and 'diversity'. To fully understand the ins and outs of this
  trade-off, you might want to give a look at the piece, which you can find in the",
  actionLink("go_to_about", "About", style = "color: #47484A; text-decoration: underline;"),
  "section.", br(),
  br(),
  strong(myblue("Repeated use through institutionalization")), br(),
  "In short, when a mini-public is organized once, this trade-off is only of limited relevance,
  because sortition likelihoods are low anyway and the social diversity on which to draw is (a priori) still substantive
  – regardless of the population size of your polity. But when mini-publics are institutionalised and organized repetitively,
  both the sortition likelihoods and the progressive reduction of available citizens with diverse backgrounds can become substantive.
  While the former is great, the latter can become a problem if not managed properly.", br(),
  br(),
  strong(myblue("Calculating lifetime selection vs. exhaustion chances")), br(),
  "How substantive sortition chances and exhaustion of social diversity are, and how to manage them,
  depends on a series of parameters that can be set in the sidebar below.
  Based on these, this application will calculate the sortition likelihoods,
  the progressive reduction of available citizens from social groups with different backgrounds and acceptance rates,
  and how often you can organize a mini-public in your polity before the latter becomes a problem.", br(),
  br(),
  strong(myblue("Premise: two-round sortition with solicitation before selection")), br(),
  "Mini-publics are usually sortitioned in two rounds. In a first round, invitations are sent to an (over)sample of the
  population to see who would accept to participate. In a second round, the final participants are sortitioned among all those who
  accepted in the first round, while stratifying along socio-demographics such as gender, age, education or geography. Below, I thus
  distinguish solicitation (in the first round) from selection (in the second round) likelihoods.", br(),
  br(),
    
  sidebarLayout(
    sidebarPanel(
      
      # Parameters
      titlePanel(strong("Parameters")),
      
      ## Warnings
      uiOutput("WarningText"),
    
      numericInput("Pop", "Population size of your polity",
                   min = 1e3, max = 1e8, value = 1e6),
    
      tagList(
        tags$label(HTML("Number of solicited citizens per mini-publics<br/>(1st sortition round)"), `for` = "N_Soli_DMP"), br(),
        helpText("Should be higher than the number of selected citizens, divided by the acceptance share (considering all social groups)"),
        numericInput("N_Soli_DMP", NULL, value = 3000, min = 1),
      ),
      
      numericInput("N_Sele_DMP", HTML("Number of selected citizens per mini-public<br/>(2nd sortition round)"),
                   value = 50, min = 1),
      
      sliderInput("S_Acc", label="Share of solicited citizens who accept the invitation",
                  min = 0, max = 100, post  = " %", step = 0.5, value = 10),
      
      numericInput("N_DMP_Year", "Number of mini-publics per year",
                   value = 1, min = 1),
      
      numericInput("AE", "Minimum age to participate",
                   value = 18, min = 1),
      
      tagList(
        tags$label("Demographics", `for` = "Demo"), br(),
        
        conditionalPanel(
          condition = "input.AE == 16 || input.AE == 18",
          helpText(
            "Define life expectancy, share of eligible citizens and population growth based on country averages (World Bank data) or manually"
          ),
          selectInput("Demo", NULL, choices = ctry_list)
        ),
        
        conditionalPanel(
          condition = "input.AE != 16 && input.AE != 18",
          helpText(
            "Demographics have to be set manually for eligibility ages other than 16 or 18", br(), br(),
          )
        ),
    
      ),
      
      ## Conditional panel
      conditionalPanel(condition = "input.Demo == 'Manual input' || (input.AE != 16 && input.AE != 18)",
      
      numericInput("LE", "Life expectancy",
                   value = 73, min = 1),
    
      tagList(
        tags$label("Share of eligible citizens", `for` = "S_Elig"), br(),
        helpText("Share of population that reached eligibility age and is not excluded for other reasons"),
        sliderInput("S_Elig", NULL, min = 0, max = 100, post  = " %", value = 69)
      ),
      
      sliderInput("R_Pop_Cha", label="Population growth/shrinking over the next generation",
                  min = -5, max = 5, post  = " %", step = 0.5, value = 0.7),
      
      ),
      
      # Advanced parameters & assumptions
      accordion(open = FALSE,
                
        ## Advancement parameters
        accordion_panel("Advanced parameters",
                        
                        tagList(
                          tags$label("Share of citizens who would ever accept the invitation", `for` = "S_Ever"), br(),
                          helpText("Difficult to estimate but set here by default to 2 x regular acceptance share"),
                          sliderInput("S_Ever", NULL, min = 0, max = 100, post  = " %", step = 0.5, value = 20)
                        ),
                        
                        tagList(
                          tags$label("Difference in acceptance share for underrepresented socio-demographic groups", `for` = "Acc_Diff"), br(),
                          helpText("Set by default to -35% based on existing research on participation acceptance"),
                          sliderInput("Acc_Diff", NULL, min = -100, max = 0, post  = " %", step = 0.5, value = -35)
                        ),
                        
                        numericInput("T_Pause", "Number of years citizens have to wait before participating again",
                                     value = 10,
                                     min = 1),
                        
                        numericInput("N_MaxPart_LT", "Realistic max. number of participations per lifetime",
                                     value = 2,
                                     min = 1),
                        
                        sliderInput("S_Exhaust", "Maximal share of a socio-demographic group that one wants to exhaust in a lifetime",
                                    min = 0, max = 100, post  = " %", step = 1, value = 80),
        ),
        
        ## Assumptions
        accordion_panel("Assumptions", 
                        "1) Constance of parameters over time.", br(),
                        br(),
                        "2) Combinability of all parameters ranges."
        )
      )
      
    ), # end of sidebarPanel
    
    mainPanel(
          card(
            card_header("Lifetime sortition chances"),
            plotOutput("P_Plot"),
          ),
          card(
            card_header("Exhaustion limits"),
            fluidRow(
              column(
                width = 8,
                plotOutput("S_Plot")
              ),
              column(
                width = 4,
                value_box(
                  title = HTML("Max. number of<br>mini-publics<br>per year"),
                  value = textOutput("Max_N_DMP_Year"),
                  showcase = div(bs_icon("calendar-range"), class = "bottom-right-icon"),
                ),
                br(),
                value_box(
                  title = HTML("Min. time<br>between mini-publics"),
                  value = textOutput("Min_N_Pause_DMP"),
                  showcase = div(bs_icon("hourglass"), class = "bottom-right-icon"),
                )
              )
            )
          )
    ) # end of mainPanel
  ) # end of sidebarLayout
) # end of main page / tabpanel

# UI definition ####
ui <- navbarPage(title = "",
                 id = "main_tabs",
                 bg = "#0B1C3D",
                 theme = bs_theme(bootswatch = "yeti",
                                  "navbar-light-color" = "white",          
                                  "navbar-light-hover-color" = "white",
                                  "navbar-light-active-color" = "white",
                                  "border-radius" = "0.75rem",
                                  "card-cap-bg" = "#0B1C3D",   
                                  "card-cap-color" = "white"),
                 header = tags$head(tags$style(HTML("
                           .bottom-right-icon{
                             position: absolute;
                             top: 10px;
                             right: 10px;
                             font-size: 2rem;
                             opacity: 0.2; 
                           }
                           .card-value-box{
                             position: relative;
                             overflow: hidden;
                           }
                           .navbar-nav .nav-link{
                             font-weight: normal !important;
                           }
                           .navbar-nav .nav-link.active{
                             font-weight: bold !important;
                           }
                           .nav-link.active, 
                           .nav-tabs .nav-link.active, 
                           .navbar-nav .nav-link.active{
                            font-weight: normal !important;
                           }
                           "))),
                 main_page,
                 about_page
)

# Server logic ####
server <- function(input, output, session){
  
  ## About link
  observeEvent(input$go_to_about,{
    updateNavbarPage(session, "main_tabs", selected = "about_tab")
  })
  
  ## Set S_Ever by default to twice S_Acc 
  observe({
    new_val <- 2 * input$S_Acc
    new_val <- min(new_val, 100)   #Cap at 100%
    updateSliderInput(session, "S_Ever", value = new_val)
  })
  
  ## Set Demographics based on country selection
  observeEvent(input$Demo,{
    req(input$Demo) 
    if(input$Demo != "Manual input" && input$Demo %in% pop_pr$Country){
      country_data <- pop_pr[pop_pr$Country == input$Demo, ]
      elig_value <- if(input$AE == 16){
        country_data$Pop.share.16P_2020
      }else{
        country_data$Pop.share.18P_2020
      }
      updateNumericInput(session, "LE", value = round(country_data$Life.exp_2023))
      updateSliderInput(session, "S_Elig", value = elig_value)
      updateSliderInput(session, "R_Pop_Cha", value = country_data$R_Pop_Cha)
    }
  })
  
  observeEvent(input$AE,{
    req(input$Demo)
    if(input$Demo != "Manual input" && input$Demo %in% pop_pr$Country){
      country_data <- pop_pr[pop_pr$Country == input$Demo, ]
      elig_value <- if(input$AE == 16){
        country_data$Pop.share.16P_2020
      }else{
        country_data$Pop.share.18P_2020
      }
      updateSliderInput(session, "S_Elig", value = elig_value)
    }
  })
  
  ## Warnings
  output$WarningText <- renderUI({
    
    # Extract inputs
    Pop <- input$Pop
    S_Elig <- input$S_Elig / 100
    N_Soli_DMP <- input$N_Soli_DMP
    N_Sele_DMP <- input$N_Sele_DMP
    N_DMP_Year <- input$N_DMP_Year
    S_Acc <- input$S_Acc / 100
    Acc_Diff <- input$Acc_Diff / 100
    S_Acc_LowG <- S_Acc * (1+Acc_Diff)
    
    # Thresholds
    threshold_max_soli <- Pop * S_Elig
    threshold_min_soli <- N_Sele_DMP / (S_Acc_LowG)
    
    # Conditions
    cond_too_many <- N_Soli_DMP > threshold_max_soli
    cond_too_few  <- N_Soli_DMP < threshold_min_soli
    
    # If neither condition applies, return NULL = no warning
    if(!(cond_too_many || cond_too_few)) return(NULL)
    
    # Start building the HTML
    lines <- c()
    
    if(cond_too_many) {
      lines <- c(lines, glue("
        <li>
          You are <strong>soliciting more citizens</strong> (in the first sortition round) (currently {N_Soli_DMP}) <strong>than your eligible population</strong> (currently {Pop} x {S_Elig} = {threshold_max_soli}).
        </li>
      "))
    }
    
    if(cond_too_few) {
      lines <- c(lines, glue("
        <li>
          You are <strong>not soliciting enough citizens</strong> (in the first sortition round) to fill your mini-public.
          You need to solicite at least as many citizens as you want to select for the mini-public (currently {N_Sele_DMP}),
          corrected for (divided by) the share of citizens who accept the solicitation (currently {S_Acc*100}%),
          taking into account (multiplied by) the lower acceptance shares of certain social groups (currently {Acc_Diff*100}%, see advanced parameters).
          I.e. you need to solicite <strong>at least {ceiling(threshold_min_soli)}</strong> citizens
          ( {N_Sele_DMP} ÷ ({S_Acc} x (1{Acc_Diff})) ).
        </li>
      "))
    }
    
    HTML(glue("
      <div style='color:rgba(208, 45, 57);'>
        <strong>Warning:</strong>
        <ul style='list-style-position: outside; padding-left: 1em;'>
          {paste(lines, collapse = '')}
        </ul>
      </div>
    "))
  })
  
  ## Likelihood plot
  output$P_Plot <- renderPlot({
    
    Pop <- input$Pop
    S_Elig <- input$S_Elig / 100
    LE <- input$LE
    AE <- input$AE
    N_Soli_DMP <- input$N_Soli_DMP
    N_Sele_DMP <- input$N_Sele_DMP
    N_DMP_Year <- input$N_DMP_Year
    S_Acc <- input$S_Acc / 100
    R_Pop_Cha <- input$R_Pop_Cha / 100
    Acc_Diff <- input$Acc_Diff / 100
    
    factor_LowG <- 1 + Acc_Diff 
    factor_HighG <- 1 - Acc_Diff 
  
    P_Soli <- p_Soli(Pop, S_Elig, N_Soli_DMP, N_DMP_Year, LE, AE, R_Pop_Cha)
    P_Sele_MeanG <- p_Sele(Pop, S_Elig, S_Acc, N_Sele_DMP, N_DMP_Year, 1, LE, AE, R_Pop_Cha)
    P_Sele_LowG <- p_Sele(Pop, S_Elig, S_Acc * factor_LowG, N_Sele_DMP, N_DMP_Year, 1, LE, AE, R_Pop_Cha)
    P_Sele_HighG <- p_Sele(Pop, S_Elig, S_Acc * factor_HighG, N_Sele_DMP, N_DMP_Year, 1, LE, AE, R_Pop_Cha)
    
    Scen <- c("P_Soli", "P_Sele", "P_Sele", "P_Sele")
    Type <- c("All", "MeanG", "LowG", "HighG")
    Prob <- c(P_Soli, P_Sele_MeanG, P_Sele_LowG, P_Sele_HighG)
    p_df <- data.frame(Scen, Type, Prob)
    
    p_df$Scen <- factor(p_df$Scen, levels = c("P_Soli", "P_Sele"))
    p_df$Type <- factor(p_df$Type, levels = c("All", "LowG", "MeanG", "HighG"))
    
    ggplot(p_df, aes(x = Scen, y = Prob, fill = Type)) +
           geom_bar(data = subset(p_df, Scen == "P_Soli"), stat = "identity", width = 0.3) +
           geom_text(data = subset(p_df, Scen == "P_Soli"),
                     aes(label = paste0(round(Prob * 100, 1), "%")),
                     vjust = -0.5) +
           geom_bar(data = subset(p_df, Scen == "P_Sele"), stat = "identity", width = 0.8,
                    position = position_dodge(width = 1)) +
           geom_text(data = subset(p_df, Scen == "P_Sele"),
                     aes(label = paste0(round(Prob * 100, 1), "%")),
                     vjust = -0.5,
                     position = position_dodge(width = 1)) +
           scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
           scale_fill_manual(values = my4col,
                             labels = c("Same for all citizens",
                                        paste0("Citizens in a socio-demographic group with lower acceptance likelihood (here ", input$Acc_Diff, "%), i.e. higher individual selection likelihood"),
                                        "Citizens in a socio-demographic group with average acceptance likelihood",
                                        paste0("Citizens in a socio-demographic group with higher acceptance likelihood (here +", -input$Acc_Diff,"%), i.e. lower individual selection likelihood"))) +
           facet_wrap(~Scen, scales = "free_x",
                      labeller = as_labeller(c(P_Soli = "atop(bold('Probability of being solicited once in a lifetime'), 'i.e. in the 1st sortition round')",
                                               P_Sele = "atop(bold('Probability of being selected once in a lifetime'), 'i.e. in the 2nd sortition round')"),
                                               default = label_parsed)) +
           labs(x = NULL, y = NULL) +
           theme_minimal() + theme(panel.grid.major.x = element_blank(),
                                   axis.text.x = element_blank(),
                                   strip.text = element_text(size = 14, lineheight = 1.25),
                                   legend.position = "bottom",
                                   legend.title = element_blank(),
                                   legend.direction = "vertical",
                                   legend.text = element_text(size = 12))
    
  })
  
  ## Exhaustion plot
  output$S_Plot <- renderPlot({
    
    Pop = input$Pop
    S_Elig = input$S_Elig / 100
    S_Ever = input$S_Ever / 100
    N_Sele_DMP = input$N_Sele_DMP
    N_DMP_Year = input$N_DMP_Year
    LE = input$LE
    AE = input$AE
    T_Pause = input$T_Pause
    N_MaxPart_LT = input$N_MaxPart_LT
    R_Samp_G = 1 
    R_Pop_Cha = input$R_Pop_Cha / 100
    Acc_Diff <- input$Acc_Diff / 100
    Exhaust_lim <- 1 - input$S_Exhaust / 100
    
    factor_LowG <- 1 + Acc_Diff 
    factor_HighG <- 1 - Acc_Diff 
    
    S_Exhaust_MeanG <- s_Exhaust(Pop, S_Elig, S_Ever,              N_Sele_DMP, N_DMP_Year, LE, AE, T_Pause, N_MaxPart_LT, R_Samp_G = 1, R_Pop_Cha)
    S_Exhaust_LowG  <- s_Exhaust(Pop, S_Elig, S_Ever*factor_LowG,  N_Sele_DMP, N_DMP_Year, LE, AE, T_Pause, N_MaxPart_LT, R_Samp_G = 1, R_Pop_Cha)
    S_Exhaust_HighG <- s_Exhaust(Pop, S_Elig, S_Ever*factor_HighG, N_Sele_DMP, N_DMP_Year, LE, AE, T_Pause, N_MaxPart_LT, R_Samp_G = 1, R_Pop_Cha)
    
    Type  <- c("MeanG", "LowG", "HighG")
    Share <- c(1-S_Exhaust_MeanG, 1-S_Exhaust_LowG, 1-S_Exhaust_HighG)
    s_df <- data.frame(Type, Share)
    s_df$Type <- factor(s_df$Type, levels = c("LowG", "MeanG", "HighG"))
    neg_df <- subset(s_df, Share < 0)
    
    ggplot(s_df, aes(x = Type, y = Share)) +
           geom_col(aes(fill = Type), width = 0.6) +
           {if(nrow(neg_df) > 0){
              lapply(seq_len(nrow(neg_df)), function(i){
              xpos <- as.numeric(neg_df$Type[i])
              annotation_raster(stripe_pattern,
                                xmin = xpos - 0.3, xmax = xpos + 0.3,
                                ymin = neg_df$Share[i], ymax = 0,
                                interpolate = FALSE)
           })}} +
           geom_text(aes(label = paste0(round(Share * 100, 1), "%"), vjust = ifelse(Share < 0, 1.5, -0.5))) +
           geom_hline(yintercept=Exhaust_lim, linetype="dashed", color = "black", linewidth=0.5) +
           annotate("text", x = 0, y = 0.2, label = "Exhaustion", hjust = -0.25, vjust = -0.5, size = 4, color = "black") +
           annotate("text", x = 0, y = 0.2, label = "limit",      hjust = -0.70, vjust = 1.5, size = 4, color = "black") +
           scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                              limits = c(min(0, min(Share)), 1),
                              breaks = seq(0, 1, 0.2),
                              minor_breaks = seq(0.1, 0.9, 0.2)) +
           scale_fill_manual(values = my3col) +
           labs(title = "Remaining share of citizens that are eligible and willing to participate\nafter annual sortition over a lifetime", x = NULL, y = NULL) +
           theme_minimal() + theme(panel.grid.major.x = element_blank(),
                                   axis.text.x = element_blank(),
                                   plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
                                   legend.position = "none")
    })
  
  ## Limit values
  output$Max_N_DMP_Year <- renderText({
    Max_N_DMP_Year <- floor(
                      max_DMP_year(Pop = input$Pop,
                                      S_Elig = input$S_Elig / 100,
                                      S_Ever = (input$S_Ever / 100) * (1 + input$Acc_Diff / 100),
                                      N_Sele_DMP = input$N_Sele_DMP,
                                      LE = input$LE,
                                      AE = input$AE,
                                      T_Pause = input$T_Pause,
                                      N_MaxPart_LT = input$N_MaxPart_LT,
                                      R_Samp_G = 1,
                                      R_Pop_Cha = input$R_Pop_Cha / 100,
                                      S_Exhaust = input$S_Exhaust/100)
                      )
    if(Max_N_DMP_Year < 1){
      "Less than one"
    } else {
      Max_N_DMP_Year
    }
    
  })
  
  output$Min_N_Pause_DMP <- renderText({
    format_wait_time(
      min_year_wait(Pop = input$Pop,
                    S_Elig = input$S_Elig / 100,
                    S_Ever = (input$S_Ever / 100) * (1 + input$Acc_Diff / 100),
                    N_Sele_DMP = input$N_Sele_DMP,
                    LE = input$LE,
                    AE = input$AE,
                    T_Pause = input$T_Pause,
                    N_MaxPart_LT = input$N_MaxPart_LT,
                    R_Samp_G = 1,
                    R_Pop_Cha = input$R_Pop_Cha / 100,
                    S_Exhaust = input$S_Exhaust/100)
    )
  })

} # end of Server logic

# App ####
shinyApp(ui = ui, server = server)
