/***************************************************************************
* Title: Do file for Blattman and Annan (2013), "Swords into ploughshares?"
* Date: Oct 2013
****************************************************************************/

/*********** CONTENTS	****************

	1.0 Stata preparation and definitions
	1.1 Set directory and open dataset
	1.2 Define OUTREG program
	2.0 Main tables
	3.0 Appendix

****************************************/
  
/********************************************
**** 1. STATA PREPARATION & DEFINITIONS ****
*********************************************/

	clear
	cap clear matrix 
	set mem 200m
	set more off
	version 12
	 
// 1.1 Set directories and open dataset

	// Location of data
	
			gl LMA "*INSERT WORKING DIRECTORY HERE*"
			
	// Location of output
	
		// Set raw output directory	
			cd "$LMA/Analysis"
	 
		// Set global for table output 
			gl version "aug12"

	use "$LMA/analysis_final", clear

	
	
// 1.2 Define OUTREG program

* ***	
	cap program drop outLMA0
	program def outLMA0
			

	end	

* ***	

	cap program drop outLMA1
	program def outLMA1
			
		// Label of dependent variables
		local lab : var label $Y 
		
		// Control Mean
		qui sum $Y if $Z1==0 & sample==1
		local Ymean = r(mean)
				
		// Outreg
		outreg2 using $table.xml, excel aster(se) bdec(3) br label ctitle(`lab') drop (S_* $controls_main) addstat(Control Mean, `Ymean')
	end	
	

* ***		
	
	cap program drop outLMA2
	program def outLMA2
			
		// Label of dependent variables
		local lab : var label $Y 
		
		* E1 Female Treatment Effect 
		 lincom $Xsum
							scalar Xsumcoeff5 = r(estimate)
							scalar Xsumpval5 = 2*ttail( e(N)-e(df_m) , abs(r(estimate)/r(se)))
							local Xsumse5 = r(se)
							local Xsumse5r = round(`Xsumse5', .001)
							local pstar5
							if Xsumpval5<=0.01 { 
								local pstar5 "*" 
							}
						 	if Xsumpval5<=0.05 { 
								local pstar5 "`pstar5'*" 
		 					}
							if Xsumpval5<=0.1 { 
								local pstar5 "`pstar5'*" 
							}
							local Xsumse5star "[`Xsumse5r']`pstar5'" 

		// Male Control Mean
		qui sum $Y if $Z1==0 & $Z2==0 & sample==1
		local Y1mean = r(mean)
		* display `Y1mean'
		
		// Female Control Mean
		qui sum $Y if $Z1==0 & $Z2==1 & sample==1
		local Y2mean = r(mean)
		
		// Outreg
		if (`Y2mean'!=0) outreg2 using $table.xml, excel aster(se) bdec(3) br label ctitle(`lab') drop(S_* $controls_main) /// 
		addstat(Male Control Mean, `Y1mean', Female Control Mean, `Y2mean', Female Treatment Effect, Xsumcoeff5, Female Pval, Xsumpval5) addtext (Female SE , "`Xsumse5star'") 
	
		if (`Y2mean'==0) outreg2 using $table.xml, excel aster(se) bdec(3) br label ctitle(`lab') drop(S_* $controls_main) /// 
		addstat(Male Control Mean, `Y1mean', Female Control Mean, `Y2mean', Female Treatment Effect, Xsumcoeff5, Female P-Value, Xsumpval5) addtext (Female SE , "`Xsumse5star'")
	
	end	
		
	
* ***	

	cap program drop outLMA3
	program def outLMA3
			
		// Label of dependant variables
		local lab : var label $Y 
		
		// training coeff
		qui lincom $Xsum2
			local Xsumcoeff = r(estimate)
			local Xsumpval = 2*ttail( e(N)-e(df_m) , abs(r(estimate)/r(se)))
			*display `Xsumcoeff'
			*display `Xsumpval'

		// Control Mean
		qui sum $Y if $Z1==0 & sample==1
		local Ymean = r(mean)
				
		// Male Treatment Effect, percentage change
		local X1mean = _b[$X1]/`Ymean'
		
		// Specialized in agriculture Treatment Effect, percentage change
		local X3mean = ( _b[$X1] + _b[$X3]) /`Ymean'
		
		// Outreg
		outreg2 using $table.xml, excel aster(se) bdec(3) br label ctitle (`lab') drop (S_* $baseline) /// 
		addstat(Control Mean, `Ymean', Male Specialized in Agriculture Treatment Effect, `Xsumcoeff', Male Specialized in Agriculture P Value, `Xsumpval', ///
		Not specialized in Poultry Percentage, `X1mean', Specialized in Poultry Percentage, `X3mean' )
	
	end
	
	/* Define globals */
	gl baseline "age_bas livespouse_bas children_bas healthproblem_bas educ_bas  prob_of_attend_bas wealth_index_bas savingstock_usd_bas_p99 debtstock_usd_bas_p99 agrexp_bas  hostility_bas mainresource_bas mainnonag_bas mainother_bas farmint_very_bas combatant_bas timefactmonthtot_bas_p99 ease_postwar_z_bas rel_commanders_z_bas  patienceindex_bas riskindex_bas" 

//  1.3 Define Globals

	* Outcomes
		gl immediate "treated_totdays treated_graduate package_part1_end package_part2_end"
		gl agriculture "agrenlastseasondum_end agrengagednowdum_end plotcultacres_end tenacres__end farminterest_z_end farmgoodliv_dum_end farminterest_dum farmintfuture_dum_end raiseanintfut_dum_end"
		gl income "economic_index1_end profit2sum4w_end_p99 illicitprof2_v2_p99_end miningprof2_p99_end rubtapprof2_p99_end sawingprof2_p99_end legalprof2_v2_p99_end agriculprof2_p99_end farmprof2_p99_end animalsprof2_p99_end cuttingprof2_p99_end palmprof2_p99_end huntingprof2_p99_end nonfarmprof2_p99_end petbusprof2_p99_end buysellprof2_p99_end roadprof2_p99_end   peimpeimprof2_p99_end tradeprof2_p99_end officeprof2_p99_end hustleprof2_p99_end otherprof2_p99_end wealth_index_end "
		gl occ_choice "hrsworked4w7d_end actillicit4whrs_v27d_end actlogging4whrs7d_end actminingact4whrs7d_end actrubbertap4whrs7d_end  actlegal4whrs_v27d_end actownagricultural4whrs7d_end actfarm4whrs7d_end actanimals4whrs7d_end actcutting4whrs7d_end actpalm4whrs7d_end acthunting4whrs7d_end  nonfarm7d_end actcasual4whrs7d_end actbusiness4whrs7d_end actskilled4whrs7d_end  actother4whrs7d_end illicit_dummy_v2_end selldrug_end stealsintensitystd_end arrest_end gun_end "
		gl fightwar_comm "rel_commanders_end peercommand_end relcomm_end jobcomm_end repcomm_end talktocommander_end "
		gl fightwar_excom "rel_excoms_end peerexcom_end fexcoms_dummy_end fightwarunit_end friendspeakabtwar_z_end"
		
		gl agriculture1 "agrengagednowdum_end plotcultacres_end  farmgoodliv_dum_end farmintfuture_dum_end raiseanintfut_dum_end"
		gl occ_choice1 "hrsworked4w7d_end actillicit4whrs_v27d_end actlogging4whrs7d_end actminingact4whrs7d_end actrubbertap4whrs7d_end actownagricultural4whrs7d_end actfarm4whrs7d_end actanimals4whrs7d_end actcutting4whrs7d_end actpalm4whrs7d_end acthunting4whrs7d_end  nonfarm7d_end  actother4whrs7d_end illicit_dummy_v2_end selldrug_end stealsintensitystd_end "
		gl income1 "economic_index1_end profit2sum4w_end_p99 wealth_index_end "
		gl fightwar_ic1 "mobil_ic_z_end mobil_ic_mod_end $fight_ic_mod mobil_ic_mild_end $fight_ic_mild"
		gl farming "brush_dum_end nursery_dum_end plant_dum_end crop_dum_end raiseanimal_dum_end sellanimal_dum_end"
		gl fightwar_excom1 "rel_excoms_end peerexcom_end fexcoms_dummy_end fightwarunit_end friendspeakabtwar_z_end"
		gl fightwar_comm1 "rel_commanders_end peercommand_end relcomm_end jobcomm_end repcomm_end"
		gl peers1 "peergroupindexstd_end peerbusiness_end peercheer_end peerguard_end peerdrugs_end peerpickpocket_end peerbigpal_end"
		gl hostility1 "hostilitystd_end badvex_resc_end threaten_resc_end takethings_resc_end palavas_end warnamefriend_end"
		gl attitudes_violence1 "violsolutionstd_end strangerrob_dum_end owetakesthg_dum_end corruptleaderbeaten_dum_end girlrape_dum_end "
		gl participation1 "participatestd_end leader_end volwater_dum_end commadvice_dum_end makepeace_dum_end"

		gl fight_ic_mild "talkconfusion_dum_end icpartisan_dum_end peoplegoneic_dum_end promisemoneyic_dum_end"
		gl fight_ic_mild_expart "talktocommander_end talkconfusion_dum_end icpartisan_dum_end peoplegoneic_dum_end promisemoneyic_dum_end"
		gl fight_ic_mod "talktocommander_end ictribefight_dum_end talkgoic_dum_end goic250_dum_end goic500_dum_end goic1000_dum_end goborderic_dum_end meetingic_dum_end meetingicgo_dum_end moneyic_dum_end willingfightic_dum_end plansfightic_dum_end"		
		gl fight_ic_mod_border "talktocommander_end ictribefight_dum_end talkgoic_dum_end goic250_dum_end goic500_dum_end goic1000_dum_end goborderic_dum_end meetingic_dum_end meetingicgo_dum_end moneyic_dum_end willingfightic_dum_end plansfightic_dum_end bordertown_end"
		gl fight_ic_mod_extalk "ictribefight_dum_end talkgoic_dum_end goic250_dum_end goic500_dum_end goic1000_dum_end goborderic_dum_end meetingic_dum_end meetingicgo_dum_end moneyic_dum_end willingfightic_dum_end plansfightic_dum_end"
		gl fight_ic_mod_exgo1000 "talktocommander_end ictribefight_dum_end talkgoic_dum_end goic250_dum_end goic500_dum_end goborderic_dum_end meetingic_dum_end meetingicgo_dum_end moneyic_dum_end willingfightic_dum_end plansfightic_dum_end"
		gl fightwar_ic "mobil_ic_z_end mobil_ic_mod_end mobil_ic_mod_extalk_end $fight_ic_mod mobil_ic_mild_end $fight_ic_mild"
		gl fightwar_ic_sens "mobil_ic_end mobil_ic_extalk_end mobil_ic_expart_end mobil_ic_extalkpart_end mobil_ic_mod_end mobil_ic_mod_border_end bordertown_end  mobil_ic_mod_extalk_end  mobil_ic_mod_exgo1000_end"
		gl fight_hypo "militarybushright_dum militarybushthink_dum fightwar_dum gobush_dum secretmeeting_dum weaponsget_dum"

		gl antisocial_social "antisocial_index_end stealsintensitystd_end arrest_end violsolutionstd_end hostilitystd_end  social_index_end peergroupindexstd_end participatestd_end socialsupport_indexstd_end famrelationship_indexstd_end"
		gl peers "peergroupindexstd_end peerschool_end peercommmtg_end peerchurch_end peerbusiness_end peersave_end peertrust_end peerwork_end peershare_end peercheer_end peerguard_end peerdrunk_end peerbeg_end peerdrugs_end peergamble_end peerpickpocket_end peerburglary_end peerrobbers_end peersmallpal_end peerbigpal_end" 
		gl participation "participatestd_end groups_in_end gleader_end leader_end commmeet_end cando_end volroad_dum_end volwater_dum_end voloth_dum_end bigman_end startgroup_end commadvice_dum_end makepeace_dum_end palavahelp_end"
		gl hostility "hostilitystd_end badvex_resc_end badreact_resc_end hardjokes_resc_end frustrated_resc_end baddestroy_resc_end badadvice_resc_end cheat_resc_end troubelsome_resc_end sc_selfdiscipline_resc_end threaten_resc_end takethings_resc_end palavas_end police_end warnamefriend_end"
		gl attitudes_violence "violsolutionstd_end strangerrob_dum_end owetakesthg_dum_end knowncriminal_dum_end womansassiwoo_dum_end storekeeperpunish_dum_end killstorekeeppun_dum_end beatwomen_dum_end destroyproperty_dum_end stealfriendsgirl_dum_end corruptleaderbeaten_dum_end beat_dum_end girlrape_dum_end "
	
		gl other_outcomes "migratecounty_end migrate_end commchange6mdum_end oneyear_end "

		
		gl outcomes "$agriculture $income $occ_choice $fightwar_comm $fightwar_excom $fight_hypo $fight_ic_mild $fight_ic_mod $antisocial_social $other_outcomes"
		
	* Baseline vectors
		gl demog_bas "bas_missing age_bas age2_bas age3_bas muslim_bas gola_bas kpelle_bas kru_bas mano_bas sapo_bas livespouse_bas children_bas disabled_dum_bas injured_dum_bas ill_dum_bas alcohol_freq_bas riskindex_bas prob_of_attend_bas"
		gl capital_bas "wealth_index_bas incomemo_usd_bas_p99 savingstock_usd_bas_p99 savesmonthly_bas debtstock_usd_bas_p99"
		gl ag_exp_bas "monthsagr_bas animalsyrs_bas farmyrs_bas farmsell_bas farmsize_acres_bas"
		gl employment_bas "days_emp7_bas mainmining_bas mainrubber_bas mainother_bas mainnonag_bas mainagricul_bas mainfirewood_bas mainbushmeat_bas koo_bas trade_bas business_bas casualroad_bas rubber_bas mining_bas log_bas hunt_bas otherwork_bas illicitdum_bas farmint_very_bas wantagrskills_bas tenacres_bas" 
		gl education_bas "educ_bas lowlit_bas highlit_bas mathscore_bas monthstrain_bas"
		gl psychosocial_bas "distress_bas PTSD_bas famrel_index_bas" 	
		gl aggression_bas "hostility_bas pallead_bas palneigh_bas fights_dum_bas weapons_dum_bas"
		gl war_exper_bas "combatant_bas frontlineever_bas timefactmonthtot_bas_p99 violentacts_bas regret_bas viol_self_bas viol_others_bas lifebetter_bas accfam_bas accneigh_bas troublefam_bas troubletown_bas troublelive_bas"
		gl mobilize_bas "jobcomm_bas relcomm_bas rel_excom_bas repcomm_bas morewar_bas fightwar_bas fightneigh_bas"
		gl patience_bas "save_bas celebrate_bas eachwk_bas spendquick_bas riceseason_bas"
				
		gl controls_main "$demog_bas $capital_bas $employment_bas $ag_exp_bas $education_bas $psychosocial_bas $aggression_bas $war_exper_bas $mobilize_bas $patience_bas"
		gl controls_gl   " demog_bas  capital_bas  employment_bas  ag_exp_bas  education_bas  psychosocial_bas  aggression_bas  war_exper_bas  mobilize_bas  patience_bas"
		gl controls_alternate "$demog_bas incomemo_usd_bas_p99 savingstock_usd_bas_p99 savesmonthly_bas debtstock_usd_bas_p99 $ag_exp_bas $education_bas $psychosocial_bas $mobilize_bas $patience_bas"
			
	* Attrition and compliance analysis
		gl compliance "obstableprevent_bas probparticip_bas childrenleave_bas prob_of_attend_bas"
			
		gl compliancecontrols_imp "age_bas_imp human_capital_bas_imp healthproblem_bas_imp depend_bas_imp famrel_index_bas_imp rel_excom_bas_imp rel_commanders_bas_imp wealth_index_bas_imp incomemo_usd_log_bas_imp debts_bas_imp mainmining_bas_imp maincrops_bas_imp distress_bas_imp combatant_bas_imp commander alcohol_bas_imp prob_of_attend_bas obstacle_bas female skillspref_nonag_bas"
		gl attritioncontrols "age_bas_imp human_capital_bas_imp healthproblem_bas_imp depend_bas_imp famrel_index_bas_imp rel_excom_imp rel_commanders_imp wealth_index_bas_imp incomemo_usd_bas_log_imp maincrops_bas_imp distress_bas_imp combatant_bas_imp tatpcommander alcohol_bas_imp female_bas bas_missing"



//STOP
		
***********************************
******* 2. MAIN TABLES ************
***********************************
	

			
// TABLE 1: SUMMARY STATS

	
	gl table table1a
			cap erase $table.xml
			cap erase $table.txt


	foreach x in age_bas livespouse_bas children_bas healthproblem_bas educ_bas  prob_of_attend_bas wealth_index_bas savingstock_usd_bas_p99 debtstock_usd_bas_p99 agrexp_bas  hostility_bas mainresource_bas mainnonag_bas mainother_bas farmint_very_bas combatant_bas timefactmonthtot_bas_p99 ease_postwar_z_bas rel_commanders_z_bas  patienceindex_bas riskindex_bas {
		
		sum `x' if female==0 & notrandomized==0 & sample==1
			sca d_N = r(N)
		
		sum `x' if female==0 & notrandomized==0 & sample==1 & assigned_final==0
			sca a_mu = r(mean)
			
			
		reg `x' assigned_final S_* if notrandomized==0 & female==0, cluster(cluster)
			sca b_hat = _b[assigned_final]
			testparm assigned_final
			sca pstat = r(p)
		 		
			matrix E=nullmat(E)\(a_mu, b_hat, pstat, d_N)
		}	
			
	local cnames `" "Control Mean" "Regression difference" "P-Value" "Obs" "'
	local rname
	foreach x in age_bas livespouse_bas children_bas healthproblem_bas educ_bas  prob_of_attend_bas wealth_index_bas savingstock_usd_bas_p99 debtstock_usd_bas_p99 agrexp_bas  hostility_bas mainresource_bas mainnonag_bas mainother_bas farmint_very_bas combatant_bas timefactmonthtot_bas_p99 ease_postwar_z_bas rel_commanders_z_bas patienceindex_bas riskindex_bas {
		local lbl : variable label `x'
		local rname `" `rname' "`lbl'" "'
	}	
	
	xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))


		
// TABLE 2: CORRELATES OF COMPLIANCE
	gl table table2a
				
		local t2vars "age_bas livespouse_bas children_bas healthproblem_bas educ_bas  prob_of_attend_bas wealth_index_bas savingstock_usd_bas_p99 debtstock_usd_bas_p99 agrexp_bas  hostility_bas mainresource_bas mainnonag_bas farmint_very_bas combatant_bas timefactmonthtot_bas_p99 rel_commanders_z_bas patienceindex_bas riskindex_bas"
		foreach y in poultrypigs {
			local lab: var label `y' //extended macro function - desc poultrypigs - y could just be poultrypigs because i removed other stuff
					regress `y' `t2vars' R_2-R_9 if sample==1 & female==0, cluster(cluster) 
						local `y'_R2 = e(r2)
						local `y'_N = e(N)
						/* Start a counter*/
						local i = 0
						foreach x in `t2vars' {
							local ++i //increment the counter
							local var`i' "`x'" //store variable name
							local `y'_b`i' = _b[`x'] 
							local `y'_se`i' = _se[`x']
							local p`i' = 2*ttail(e(df_r),abs(_b[`x']/_se[`x']))
							local `y'_se`i' = round(``y'_se`i'',.001)
							/* Fix rounding (Sometimes it rounds 1.234123 to 1.234000000001) */
								local dec = ""
								local dec = substr("``y'_se`i''",strpos("``y'_se`i''","."),.)
								if (strlen("`dec'")>4) local `y'_se`i' = substr("``y'_se`i''",1,strpos("``y'_se`i''",".")+3)
								if (strlen("`dec'")==3) local `y'_se`i' = "``y'_se`i''0"
								if (strlen("`dec'")==2) local `y'_se`i' = "``y'_se`i''00"
								if (strlen("`dec'")<2) local `y'_se`i' = "``y'_se`i''000"
							/* Add asterisks and brackets */
							local `y'_se`i' = "[``y'_se`i'']"
							if (`p`i''<=.1) local `y'_se`i' = "``y'_se`i''*"
							if (`p`i''<=.05) local `y'_se`i' = "``y'_se`i''*"
							if (`p`i''<=.01) local `y'_se`i' = "``y'_se`i''*"
						}
					testparm `t2vars'
					local `y'_F = r(F)
					local `y'_P = r(p)
					sum `y' if sample == 1 & female == 0
					local `y'_m = r(mean)
			}
		/* Export to table */
		local I  =  `i' //creating extra rows
		local I1 = `i'+1
		local I2 = `i'+2
		local I3 = `i'+3
		local I4 = `i'+4
		preserve 
			clear
			qui set obs `I4'
			gen var = ""
				forvalues i = 1/`I' {
					replace var = "`var`i''" in `i'
				}
				replace var = "Obs" in `I1'
				replace var = "DV Mean" in `I2'
				replace var = "R2" in `I3'
				replace var = "Ftest PVal" in `I4'
			foreach y in poultrypigs {
				qui gen `y' = .
				qui gen `y'_se = ""
				forvalues i = 1/`I' {
					qui replace `y' = ``y'_b`i'' in `i'
					qui replace `y'_se = "``y'_se`i''" in `i'
				}
				qui replace `y' = ``y'_N' if var == "Obs"
				qui replace `y' = ``y'_m' if var == "DV Mean"
				qui replace `y' = ``y'_R2' if var == "R2"
				qui replace `y' = ``y'_P' if var == "Ftest PVal"
			}
			la var poultrypigs "`lab'"
			export excel using "${table}.xlsx", sheetreplace sheet("raw") firstrow(varlab)
		restore		


// TABLE 3: ECON OUTCOMES 

	global table table3a_$version
		cap erase $table.xml
		cap erase $table.txt	

		cap matrix drop E
	
		foreach x in $agriculture1 $occ_choice1 $income1 {
				
			sum `x' if assigned_final==0 & unfound_end==0 & female==0 & sample==1
				sca d_mu2 = r(mean)				
				
			sum `x' if unfound_end==0 & female==0 & sample==1
				sca d_N = r(N)	
				
		 		
			matrix E=nullmat(E)\(d_mu2, d_N)
		}	
			
	local cnames `" "Control Mean Male"  "Obs" "'
	local rname
	foreach x in $agriculture1 $occ_choice1 $income1 {
		local lbl : variable label `x'
		local rname `" `rname' "`lbl'" "'
	}	
	
	xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))
	
	global table table3b_$version
		cap erase $table.xml
		cap erase $table.txt	
		
		
		foreach y in $agriculture1 $occ_choice1 $income1 {
		
		local lab: var label `y'
		
		ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
		outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
		qui reg `y' S_* $controls_main assigned_final if sample==1 & female==0, cluster(cluster) nocons
		outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
		
		}
		


// TABLE 4: REBELLION OUTCOMES

	global table table4_$version
		cap erase $table.xml
		cap erase $table.txt	

		cap matrix drop E
	
		foreach x in $fightwar_ic1 {
	 			
			sum `x' if assigned_final==0 & unfound_end==0 & female==0 & sample==1
				sca d_mu2 = r(mean)	
				
			sum `x' if unfound_end==0 & female==0 & sample==1
				sca d_N = r(N)	
				
			matrix E=nullmat(E)\(d_mu2, d_N)
		}	
			
	local cnames `" "Control Mean Male"  "Obs" "'
	local rname
	foreach x in $fightwar_ic {
		local lbl : variable label `x'
		local rname `" `rname' "`lbl'" "'
	}	
	
	xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3))
	
	

	global table table4b_$version
		cap erase $table.xml
		cap erase $table.txt	
		
		
		foreach y in $fightwar_ic1 {
		
			local lab: var label `y'
			
			qui ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
			qui reg `y' S_* $controls_main assigned_final if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
		}	



// TABLE 5: OUTCOMES WITH POULTRY/PIGS INTERACTION			

	gl table table5
				cap erase $table.xml
				cap erase $table.txt

	foreach y in agrengagednowdum_end hrsworked4w7d_end actillicit4whrs_v27d_end actlegal4whrs_v27d_end actfarm4whrs7d_end actanimals4whrs7d_end illicit_dummy_v2_end mobil_ic_z_end mobil_ic_mod_end mobil_ic_mild_end  {
	
		local lab: var label `y'
		
		regress `y' S_* $controls_main assigned_final assigned_pigs_poultry if sample==1 & female==0, cluster(cluster) nocons
		testparm assigned_pigs_poultry
		lincom assigned_final+assigned_pigs_poultry
			scalar Xsumcoeff5 = r(estimate)
			scalar Xsumpval5 = 2*ttail( e(N)-e(df_m) , abs(r(estimate)/r(se)))
			local Xsumse5 = r(se)
			local Xsumse5r = round(`Xsumse5', .001)
			local pstar5
			if Xsumpval5<=0.01 { 
				local pstar5 "*" 
			}
		 	if Xsumpval5<=0.05 { 
				local pstar5 "`pstar5'*" 
				}
			if Xsumpval5<=0.1 { 
				local pstar5 "`pstar5'*" 
			}
			local Xsumse5star "[`Xsumse5r']`pstar5'" 
	
		// Male Control Mean
		qui sum `y' if assigned_final==0 & sample==1 & unfound_end==0 & female==0
		local Y1mean = r(mean)
		* display `Y1mean'
		
		
		// Outreg
		outreg2 using $table.xml, excel aster(se) bdec(3) br label ctitle(`lab') drop(S_* $controls_main) /// 
		addstat(Male Control Mean, `Y1mean',  Pigs Treatment Effect, Xsumcoeff5, Pigs Pval, Xsumpval5) addtext (Pigs SE , "`Xsumse5star'") 
		
		}		
		
		
// TABLE 6: NETWORK OUTCOMES
log using "$LMA/Analysis/Output/Network and socialization tables", replace

	global table table6_$version
		cap erase $table.xml
		cap erase $table.txt	

		cap matrix drop E
	
		foreach x in $fightwar_excom1 $fightwar_comm1 $peers1 socialsupport_indexstd_end famrelationship_indexstd_end  {
	 		
	 	
				
			sum `x' if assigned_final==0 & unfound_end==0 & female==0 & sample==1
				sca d_mu2 = r(mean)	
			
				
			sum `x' if unfound_end==0 & female==0 & sample==1
				sca d_N = r(N)	
				
		 		
			matrix E=nullmat(E)\(d_mu2, d_N)
		}	
			
	local cnames `" "Control Mean Male"  "Obs" "'
	local rname
	foreach x in $fightwar_excom1 $fightwar_comm1 $peers1 socialsupport_indexstd_end famrelationship_indexstd_end {
		local lbl : variable label `x'
		local rname `" `rname' "`lbl'" "'
	}	
	
	xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))
	


	global table table6b_$version
		cap erase $table.xml
		cap erase $table.txt	
		
		
		foreach y in $fightwar_excom1 $fightwar_comm1 $peers1 socialsupport_indexstd_end famrelationship_indexstd_end {
		
		local lab: var label `y'
		
		ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
		outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')

		}			
	
	
	
// TABLE 7: SOCIALIZATION OUTCOMES	

	global table table7_$version
		cap erase $table.xml
		cap erase $table.txt	

		cap matrix drop E
	
		foreach x in $hostility1 $attitudes_violence1 $participation1 democracy_end {
	 		
	 	
				
			sum `x' if assigned_final==0 & unfound_end==0 & female==0 & sample==1
				sca d_mu2 = r(mean)	
			
				
			sum `x' if unfound_end==0 & female==0 & sample==1
				sca d_N = r(N)	
				
		 		
			matrix E=nullmat(E)\(d_mu2, d_N)
		}	
			
	local cnames `" "Control Mean Male"  "Obs" "'
	local rname
	foreach x in $hostility1 $attitudes_violence1 $participation1 democracy_end {
		local lbl : variable label `x'
		local rname `" `rname' "`lbl'" "'
	}	
	
	xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))
	


	global table table7b_$version
		cap erase $table.xml
		cap erase $table.txt	
		
		
		foreach y in $hostility1 $attitudes_violence1 $participation1 democracy_end {
		
		local lab: var label `y'
		
		ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
		outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
			
			
		}
	log close
	


***********************************
******* 3. Appendix ************
***********************************
	
	// APPENDIX TABLE A.1: ATTENDANCE & COMPLIANCE STATISTICS
	**********************************

		gl table tableA1
				cap erase $table.xls
				cap erase $table.txt
			
			
			cap matrix drop E
			
			foreach x in treated_1d treated_totdays treated_graduate package_part1_end package_part2_end onepackage package_vegetable_end poultrypigs_all package_rubber_end package_other_end migrate_end spoiledpackage_end soldpackage_end commwelcome_dum_end commland_end afterprogmanpower_end afterprogcash_end afterprogseeds_end programagain_end{
				
			sum `x' if female==0 & assigned_final==1 & sample==1
				sca a_mu = r(mean)
				
			
				
			sum `x' if female==0 & treated_1d==1 & sample==1
				sca d_mu = r(mean)
				
			
				
			sum `x' if female==0 & treated_graduate==1 & sample==1
				sca f_mu = r(mean)
		
						
				matrix E=nullmat(E)\(a_mu,  d_mu,  f_mu)
			}
			
			foreach x in package_vegetable_end poultrypigs_all package_rubber_end package_other_end {
				
			sca placeholder=0
			
			count if female==0 & treated_1d==1 & sample==1 & `x'==1
				sca d_N = r(N)
			
				
			count if female==0 & treated_1d==1 & sample==1 & package_part1_end==1 & package_part2_end==1 & `x'==1
				sca d_mu = r(N)/d_N
				
			
				
			count if female==0 & treated_graduate==1 & sample==1 & package_part1_end==1 & package_part2_end==1 & `x'==1
				sca f_mu = r(N)/d_N
			
				
						
				matrix E=nullmat(E)\(placeholder,  d_mu, f_mu)
			}
			
			
				
		local cnames `" "Assigned to treatment" "Attended at least one day" "Graduated" "'
		local rname
		foreach x in treated_1d treated_totdays treated_graduate package_part1_end package_part2_end onepackage package_vegetable_end poultrypigs_all package_rubber_end package_other_end migrate_end spoiledpackage_end soldpackage_end commwelcome_dum_end commland_end afterprogmanpower_end afterprogcash_end afterprogseeds_end programagain_end package_vegetable_end poultrypigs_all package_rubber_end package_other_end {
			local lbl : variable label `x'
			local rname `" `rname' "`lbl'" "'
		}	
		
		xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))
		
	// APPENDIX TABLE A.2: SAMPLE BUDGET FOR BONG SITE
	********************************
	
	** This table is constructed in excel **
	
	

	// APPENDIX TABLE B.1: BASELINE DESCRIPTIVE STATISTICS AND TEST OF BALANCE 
	********************************
	
		global table tableB1_$version
			cap erase $table.xml
			cap erase $table.txt	

			cap matrix drop E
			
		// Balance on whether individual found at baseline

			sum bas_missing if female==0 & notrandomized==0
				sca a_mu = r(mean)
				sca r_N = r(N)
				
			sum bas_missing if female==1 & notrandomized==0
				sca b_mu = r(mean)	
				
			sum bas_missing if assigned_final==0 & notrandomized==0 & female==0
				sca c_mu = r(mean)
				
			sum bas_missing if assigned_final==1 & notrandomized==0 & female==0
				sca d_mu = r(mean)
				
			reg bas_missing assigned_final S_* if notrandomized==0 & female==0, cluster(cluster)
				sca b_hat = _b[assigned_final]
				testparm assigned_final
				sca pstat = r(p)
				
			matrix E=nullmat(E)\(a_mu, b_mu, c_mu, d_mu, b_hat, pstat, r_N)
			
		// Balance on survey characteristics
		
			foreach x in $demog_bas $capital_bas main_illicit $employment_bas $ag_exp_bas $education_bas $psychosocial_bas $aggression_bas $war_exper_bas $mobilize_bas  patienceindex_bas pregnant_bas transsex_bas {
				
			sum `x' if female==0 & notrandomized==0
				sca a_mu = r(mean)
				sca r_N = r(N)
				
			sum `x' if female==1 & notrandomized==0
				sca b_mu = r(mean)	
				
			sum `x' if assigned_final==0 & notrandomized==0 & female==0
				sca c_mu = r(mean)
				
			sum `x' if assigned_final==1 & notrandomized==0 & female==0
				sca d_mu = r(mean)
				
			reg `x' assigned_final S_* if notrandomized==0 & female==0, cluster(cluster)
				sca b_hat = _b[assigned_final]
				testparm assigned_final
				sca pstat = r(p)
					
				matrix E=nullmat(E)\(a_mu, b_mu, c_mu, d_mu, b_hat, pstat, r_N)
			}	
				
		local cnames `" "Male mean" "Female mean" "Control mean" "Treatment mean" "Regression difference" "P-Value" "Obs" "'
		local rname
		foreach x in bas_missing $demog_bas $capital_bas main_illicit $employment_bas $ag_exp_bas $education_bas $psychosocial_bas $aggression_bas $war_exper_bas $mobilize_bas  patienceindex_bas pregnant_bas transsex_bas {
			local lbl : variable label `x'
			local rname `" `rname' "`lbl'" "'
		}	
		
		xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))

		// F-test on all baseline variables (excepting strata)
			
			global table tableB1b_$version
				cap erase $table.xml
				cap erase $table.txt	
						
			reg assigned_final $controls_main if notrandomized==0 & bas_missing==0, cluster(cluster)
				testparm $controls_main
				local Fstatistic = r(F)
				local Pstat = r(p)
				outreg2 using $table.xml, excel append aster(se) br label addstat(F Statistic, `Fstatistic', P stat, `Pstat')	
				
	// TABLE B.2: 
	************************

	// TABLE B.3: "TREATMENT EFFECT" ON PREDICTED OUTCOMES
	************************
	
		gl table tableB3
		gl outcomes_B3 "farminterest_z_end economic_index1_end actillicit4whrs_v27d_end actlegal4whrs_v27d_end rel_commanders_end mobil_ic_z_end "
		
		local i = 0
		foreach Y in $outcomes_B3 {
					local ++i
					local var`i' "`Y'"
					/* Create fitted values */
					qui reg `Y' $baseline S_* if sample==1 & female==0, cluster(cluster) nocons
					predict yhat, xb
					gen regsample = e(sample)==1
					/* Full Sample */
					reg yhat assigned_final S_* if notrandomized==0 & female==0, cluster(cluster) nocons
						local b1_`i' = _b[assigned_final]
						local se1_`i' = _se[assigned_final]
						local p1_`i'= 2*ttail(e(df_r),abs(_b[assigned_final]/_se[assigned_final]))
						local N1_`i' = e(N)
						local R1_`i' = e(r2)
					qui reg yhat assigned_final if notrandomized==0 & female==0, cluster(cluster) nocons
						local R1b_`i' = e(r2)
					/* Only non-attriters */
					qui reg yhat assigned_final S_* if sample==1 & female==0 &regsample==1, cluster(cluster) nocons
						local b2_`i' = _b[assigned_final]
						local se2_`i' = _se[assigned_final]
						local p2_`i'= 2*ttail(e(df_r),abs(_b[assigned_final]/_se[assigned_final]))
						local N2_`i' = e(N)
						local R2_`i' = e(r2)
					qui reg yhat assigned_final if sample==1 & female==0 &regsample==1, cluster(cluster) nocons
						local R2b_`i' = e(r2)
					/* Format Standard Errors */
						qui foreach x in 1 2 {
							local se`x'_`i' = round(`se`x'_`i'',.001)
							/* Fix rounding (Sometimes it rounds 1.234123 to 1.234000000001) */
								local dec = ""
								local dec = substr("`se`x'_`i''",strpos("`se`x'_`i''","."),.)
								if (strlen("`dec'")>4) local se`x'_`i' = substr("`se`x'_`i''",1,strpos("`se`x'_`i''",".")+3)
								if (strlen("`dec'")==3) local se`x'_`i' = "`se`x'_`i''0"
								if (strlen("`dec'")==2) local se`x'_`i' = "`se`x'_`i''00"
								if (strlen("`dec'")<2) local se`x'_`i' = "`se`x'_`i''000"
							/* Add asterisks and brackets */
							local se`x'_`i' = "[`se`x'_`i'']"
							if (`p`x'_`i''<=.1) local se`x'_`i' = "`se`x'_`i''*"
							if (`p`x'_`i''<=.05) local se`x'_`i' = "`se`x'_`i''*"
							if (`p`x'_`i''<=.01) local se`x'_`i' = "`se`x'_`i''*"
						}
					/* Drop fitted values */
					drop yhat regsample
				}
		local I = `i'
		local J = 2*`I'
		preserve
			clear
			qui set obs `J'
			foreach v in var full N_full R2_full R2_full_nofx nonattrit N_nonattrit R2_nonattrit R2_nonattrit_nofx {
				qui gen `v' = ""
			}
			forvalues i = 1/`I' {
				local j = `i'*2-1
				local j1 = `j' + 1
				qui replace var = "`var`i''" in `j'
				qui replace full = "`b1_`i''" in `j'
				qui replace full = "`se1_`i''" in `j1'
				qui replace N_full = "`N1_`i''" in `j'
				qui replace R2_full = "`R1_`i''" in `j'
				qui replace R2_full_nofx = "`R1b_`i''" in `j'
				qui replace nonattrit = "`b2_`i''" in `j'
				qui replace nonattrit = "`se2_`i''" in `j1'
				qui replace N_nonattrit = "`N2_`i''" in `j'
				qui replace R2_nonattrit = "`R2_`i''" in `j'
				qui replace R2_nonattrit_nofx = "`R2b_`i''" in `j'
				
			}
			export excel using "${table}.xlsx", sheetreplace sheet("raw") firstrow(var)
		restore
	
		
// APPENDIX TABLE B.4: CORRELATES OF ATTRITION, COMPLIANCE
	gl table tableB4
			cap erase $table.xls
			cap erase $table.txt
				
		local t2vars "age_bas livespouse_bas children_bas healthproblem_bas educ_bas  prob_of_attend_bas wealth_index_bas savingstock_usd_bas_p99 debtstock_usd_bas_p99 agrexp_bas  hostility_bas mainresource_bas mainnonag_bas farmint_very_bas combatant_bas timefactmonthtot_bas_p99 rel_commanders_z_bas patienceindex_bas riskindex_bas"
		local treated_1d_condition "& assigned_final == 1"
		foreach y in treated_1d {
			local lab: var label `y'
					regress `y' `t2vars' R_2-R_9 if sample==1 & female==0 ``y'_condition', cluster(cluster) 
						local `y'_R2 = e(r2)
						local `y'_N = e(N)
						local i = 1
						local `y'_b`i' = "."
						local `y'_se`i' = ""
						foreach x in `t2vars' {
							local ++i
							local var`i' "`x'"
							local `y'_b`i' = _b[`x']
							local `y'_se`i' = _se[`x']
							local p`i' = 2*ttail(e(df_r),abs(_b[`x']/_se[`x']))
							local `y'_se`i' = round(``y'_se`i'',.001)
							/* Fix rounding (Sometimes it rounds 1.234123 to 1.234000000001) */
								local dec = ""
								local dec = substr("``y'_se`i''",strpos("``y'_se`i''","."),.)
								if (strlen("`dec'")>4) local `y'_se`i' = substr("``y'_se`i''",1,strpos("``y'_se`i''",".")+3)
								if (strlen("`dec'")==3) local `y'_se`i' = "``y'_se`i''0"
								if (strlen("`dec'")==2) local `y'_se`i' = "``y'_se`i''00"
								if (strlen("`dec'")<2) local `y'_se`i' = "``y'_se`i''000"
							/* Add asterisks and brackets */
							local `y'_se`i' = "[``y'_se`i'']"
							if (`p`i''<=.1) local `y'_se`i' = "``y'_se`i''*"
							if (`p`i''<=.05) local `y'_se`i' = "``y'_se`i''*"
							if (`p`i''<=.01) local `y'_se`i' = "``y'_se`i''*"
						}
					testparm `t2vars'
					local `y'_F = r(F)
					local `y'_P = r(p)
					sum `y' if sample == 1 & female == 0
					local `y'_m = r(mean)
			}
					foreach y in unfound_end {
			local lab: var label `y'
					regress `y' assigned_final `t2vars' S_* if notrandomized==0 & female==0, cluster(cluster) 
						local `y'_R2 = e(r2)
						local `y'_N = e(N)
						local i = 0
						foreach x in assigned_final `t2vars' {
							local ++i
							local var`i' "`x'"
							local `y'_b`i' = _b[`x']
							local `y'_se`i' = _se[`x']
							local p`i' = 2*ttail(e(df_r),abs(_b[`x']/_se[`x']))
							local `y'_se`i' = round(``y'_se`i'',.001)
							/* Fix rounding (Sometimes it rounds 1.234123 to 1.234000000001) */
								local dec = ""
								local dec = substr("``y'_se`i''",strpos("``y'_se`i''","."),.)
								if (strlen("`dec'")>4) local `y'_se`i' = substr("``y'_se`i''",1,strpos("``y'_se`i''",".")+3)
								if (strlen("`dec'")==3) local `y'_se`i' = "``y'_se`i''0"
								if (strlen("`dec'")==2) local `y'_se`i' = "``y'_se`i''00"
								if (strlen("`dec'")<2) local `y'_se`i' = "``y'_se`i''000"
							/* Add asterisks and brackets */
							local `y'_se`i' = "[``y'_se`i'']"
							if (`p`i''<=.1) local `y'_se`i' = "``y'_se`i''*"
							if (`p`i''<=.05) local `y'_se`i' = "``y'_se`i''*"
							if (`p`i''<=.01) local `y'_se`i' = "``y'_se`i''*"
						}
					testparm `t2vars'
					local `y'_F = r(F)
					local `y'_P = r(p)
					sum `y' 
					local `y'_m = r(mean)
			}
		/* Export to table */
		local I  =  `i'
		local I1 = `i'+1
		local I2 = `i'+2
		local I3 = `i'+3
		local I4 = `i'+4
		preserve
			clear
			qui set obs `I4'
			gen var = ""
				forvalues i = 1/`I' {
					replace var = "`var`i''" in `i'
				}
				replace var = "Obs" in `I1'
				replace var = "DV Mean" in `I2'
				replace var = "R2" in `I3'
				replace var = "PVal" in `I4'
			foreach y in unfound_end treated_1d {
				qui gen `y' = .
				qui gen `y'_se = ""
				forvalues i = 1/`I' {
					qui replace `y' = ``y'_b`i'' in `i'
					qui replace `y'_se = "``y'_se`i''" in `i'
				}
				qui replace `y' = ``y'_N' if var == "Obs"
				qui replace `y' = ``y'_m' if var == "DV Mean"
				qui replace `y' = ``y'_R2' if var == "R2"
				qui replace `y' = ``y'_P' if var == "PVal"
			}
			export excel using "${table}.xlsx", sheetreplace sheet("raw") firstrow(var)
		restore

	// APPENDIX TABLE D.1: ITT FOR MERCENARY ACTIVITIES
	************************
	
	** See code for Table 4 **
	
	// APPENDIX TABLE D.2: Extended economic impacts	
	************************
		global table tableD2a_$version
				cap erase $table.xml
				cap erase $table.txt	

				cap matrix drop E
			
				gl farming "brush_dum_end nursery_dum_end plant_dum_end crop_dum_end raiseanimal_dum_end sellanimal_dum_end "
				gl stealing "steal1_end steal2_end steal3_end steal4_end steal_violence_end steal_weapon_end steal_numb_wk_end steal_plancontinue_end steal_survive_end arrest_end" 
				
			
		foreach x in $farming stealsintensitystd_end $stealing $other_outcomes  {
					
				
						
					sum `x' if assigned_final==0 & unfound_end==0 & female==0
						sca d_mu2 = r(mean)	
					
						
					sum `x' if unfound_end==0 & female==0
						sca d_N = r(N)	
						
						
					matrix E=nullmat(E)\(d_mu2, d_N)
				}	
					
			local cnames `" "Control Mean Male"  "Obs" "'
			local rname
			foreach x in  $farming stealsintensitystd_end  $stealing  {
				local lbl : variable label `x'
				local rname `" `rname' "`lbl'" "'
			}	
			
			xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))
		
			global table tableD2b_$version
				cap erase $table.xml
				cap erase $table.txt	
			foreach y in $farming stealsintensitystd_end  $stealing $other_outcomes {
				
				local lab: var label `y'
				
				ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
				outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
					
				
						
				qui reg `y' S_* $controls_main assigned_final if sample==1 & female==0, cluster(cluster) nocons
				outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
					
					
			}					

	// APPENDIX TABLE D.3-4: Peer group quality components		
	*************************
	
	
	global table tableD34_$version
			cap erase $table.xml
			cap erase $table.txt	

			cap matrix drop E
		
			gl peers "peergroupindexstd_end peerschool_end peercommmtg_end peerchurch_end peerbusiness_end peersave_end peertrust_end peerwork_end peershare_end peercheer_end peerguard_end peerdrunk_end peerbeg_end peerdrugs_end peergamble_end peerpickpocket_end peerburglary_end peerrobbers_end peersmallpal_end peerbigpal_end" 
			gl social_support "socialsupport_indexstd_end jokekid__end carethings__end helpwork__end sharefeel__end sawwith__end helpmakeway__end borrowthing__end borrowcash__end"
			gl family_relations "famrelationship_indexstd_end famseeoften__end fammeet__end famconcern__end famenc__end famhand__end famconfuse__end famtrouble__end"
			
			foreach x in $peers $social_support $family_relations {
				
			
					
				sum `x' if assigned_final==0 & unfound_end==0 & female==0
					sca d_mu2 = r(mean)	
				
					
				sum `x' if unfound_end==0 & female==0
					sca d_N = r(N)	
					
					
				matrix E=nullmat(E)\(d_mu2, d_N)
			}	
				
		local cnames `" "Control Mean Male"  "Obs" "'
		local rname
		foreach x in $peers $social_support $family_relations {
			local lbl : variable label `x'
			local rname `" `rname' "`lbl'" "'
		}	
		
		xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))
		
		global table tableD34b_$version
			cap erase $table.xml
			cap erase $table.txt	
		foreach y in $peers $social_support $family_relations{
		
			local lab: var label `y'
			
			ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
			
					
			qui reg `y' S_* $controls_main assigned_final if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
			
			
		}					
	
	
		


		
	// APPENDIX TABLE D.5-7: Stealing, hostility, attitudes to violence, community participation components	
	***************************

		global table tableD57_$version
			cap erase $table.xml
			cap erase $table.txt	

			cap matrix drop E
			
			foreach x in $hostility $attitudes_violence $participation {
				
			
					
				sum `x' if assigned_final==0 & unfound_end==0 & female==0
					sca d_mu2 = r(mean)	
				
					
				sum `x' if unfound_end==0 & female==0
					sca d_N = r(N)	
					
					
				matrix E=nullmat(E)\(d_mu2, d_N)
			}	
				
		local cnames `" "Control Mean Male"  "Obs" "'
		local rname
		foreach x in $hostility $attitudes_violence $participation {
			local lbl : variable label `x'
			local rname `" `rname' "`lbl'" "'
		}	
		
		xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2 NBCR2))

		global table tableD57b_$version
			cap erase $table.xml
			cap erase $table.txt		
		
		foreach y in $hostility $attitudes_violence $participation {
			
			local lab: var label `y'
			
			ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
			
					
			qui reg `y' S_* $controls_main assigned_final if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
			
			
		}		
		
		
	
	// APPENDIX TABLE D.8: ROBUSTNESS
	************************
		gl sensitivity "agrengagednowdum_end economic_index1_end actillicit4whrs_v27d_end actlegal4whrs_v27d_end rel_commanders_end mobil_ic_mod_end"

		gl table tableD8a
			cap erase $table.xls
			cap erase $table.txt
			
		foreach y in $sensitivity {
			
			local lab: var label `y'		
				
				// 1 TOT with covariates & strata FE, unweighted
					qui ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) 
					outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
		
				// 2 TOT with covariates & strata FE, unweighted, unclustered
					qui ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, robust
					outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
		
				// 3 TOT without covariates but with strata FE, unweighted
					qui ivregress 2sls `y' S_* (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) 
					outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_*) ctitle (`lab') 
					
				// 4 TOT with covariates and region FE, strata weights
					qui ivregress 2sls `y' R_* $controls_main (treated_1d = assigned_final) [pw = strata_weight] if sample==1 & female==0, cluster(cluster)
					outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (R_* $controls_main) ctitle (`lab') 
					
				// 5 TOT with covariates, unweighted, using original assignment
					qui ivregress 2sls `y' $controls_main (treated_1d = assigned_initial) if sample==1 & female==0, cluster(cluster) 
					outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab') 

						}
				
					
		// BOUNDING EXERCISE FOR AVERAGE TREATMENT EFFECTS

			gl table table_D8b_positive
				cap erase $table.xml
				cap erase $table.txt
				
			gl title "Mean standarized treatment effects under varying missing data assumptions"
	
		
			foreach g in positive{
				capture matrix drop `g'
	
					foreach var in farminterest_z_end economic_index1_end actlegal4whrs_v27d_end {
					
						capture matrix drop `var'
					
						// 1. +/1 0.1 SD 
							gen `var'l10 = `var'
							
								sum `var' if assigned_final==0 & `var'!=. & female==0, d
									replace `var'l10 = r(mean) + 0.1*r(sd) if  assigned_final==0  & unfound_end==1 & female==0
							
								sum `var' if assigned_final==1 &`var'!=. & female==0, d
									replace `var'l10 = r(mean) - 0.1*r(sd) if  assigned_final==1  & unfound_end==1	& female==0	
						
						// 2. +/- .25 SD 
							gen `var'l25 = `var'
							
								sum `var' if assigned_final==0 & `var'!=. & female==0, d
									replace `var'l25 = r(mean) + 0.25*r(sd) if  assigned_final==0 & unfound_end==1 & female==0
							
								sum `var' if assigned_final==1 &`var'!=. & female==0, d
									replace `var'l25 = r(mean) - 0.25*r(sd) if  assigned_final==1 & unfound_end==1 & female==0
									
						// 3. +/- .5 SD 
							gen `var'l50 = `var'
							
								sum `var' if assigned_final==0 & `var'!=. & female==0, d
									replace `var'l50 = r(mean) + 0.5*r(sd) if  assigned_final==0 & unfound_end==1 & female==0
							
								sum `var' if assigned_final==1 &`var'!=. & female==0, d
									replace `var'l50 = r(mean) - 0.5*r(sd) if  assigned_final==1 & unfound_end==1 & female==0	 	

						
					
						foreach z in l10 l25 l50{ 
							
							sum `var'`z' if assigned_final==0 & female==0
								local `var'`z'mean = r(mean)
								display ``var'`z'mean'
							
								ivregress 2sls `var'`z' S_* $controls_main (treated_1d = assigned_final) if female==0, cluster(cluster) nocons
								
								local obs`z' = e(N)
									display `obs`z''
									
								local treated`z'coeff = _b[treated_1d]
									display `treated`z'coeff'
									
								local treated`z'perc = _b[treated_1d]/``var'`z'mean'
									display `treated`z'perc'	
									
								local treated`z'se = _se[treated_1d]
									display `treated`z'se'
							
								qui testparm treated_1d
								local treated`z'pstat = r(p)
									
							matrix mat`var's = (`treated`z'coeff' \ `treated`z'se' \ `treated`z'perc'\ `treated`z'pstat' \ `obs`z'')
								matrix list mat`var's
							
							matrix `var' = nullmat(`var'), mat`var's
								matrix list `var'
								
							cap drop `var'`z'
						}
					
					// Big matrix
						matrix `g' = (nullmat(`g') \ `var')
							matrix list `g'
							
						local lbl : variable label `var'
						local rname `" `rname' "`lbl'" "'
						local rname `" `rname' "se" "% Change" "pstat" "Obs" "'
						display `rname'		
	
				
					}	
					
				// Set colum names
					local cnames `" "Lower 0.1 SD" "Lower 0.25 SD" "Lower 0.5 SD"  "'	
							
				// Save table	
					xml_tab `g', save("$table.xml") cnames(`cnames') rnames(`rname') replace
			}
			
		
			gl table table_D8b_negative
				cap erase $table.xml
				cap erase $table.txt
				
			gl title "Mean standarized treatment effects under varying missing data assumptions"
	
		
			foreach g in negative  {
				capture matrix drop `g'
	
					foreach var in actillicit4whrs_v27d_end rel_commanders_end mobil_ic_z_end {
					
						capture matrix drop `var'
					
						// 1. +/1 0.1 SD 
							gen `var'l10 = `var'
							
								sum `var' if assigned_final==0 & `var'!=. & female==0, d
									replace `var'l10 = r(mean) - 0.1*r(sd) if  assigned_final==0  & unfound_end==1 & female==0 
							
								sum `var' if assigned_final==1 &`var'!=. & female==0, d
									replace `var'l10 = r(mean) + 0.1*r(sd) if  assigned_final==1  & unfound_end==1	& female==0
						
						// 2. +/- .25 SD 
							gen `var'l25 = `var'
							
								sum `var' if assigned_final==0 & `var'!=. & female==0, d
									replace `var'l25 = r(mean) - 0.25*r(sd) if  assigned_final==0 & unfound_end==1 & female==0
							
								sum `var' if assigned_final==1 &`var'!=. & female==0, d
									replace `var'l25 = r(mean) + 0.25*r(sd) if  assigned_final==1 & unfound_end==1 & female==0
									
						// 3. +/- .5 SD 
							gen `var'l50 = `var'
							
								sum `var' if assigned_final==0 & `var'!=. & female==0, d
									replace `var'l50 = r(mean) - 0.5*r(sd) if  assigned_final==0 & unfound_end==1 & female==0
							
								sum `var' if assigned_final==1 &`var'!=. & female==0, d
									replace `var'l50 = r(mean) + 0.5*r(sd) if  assigned_final==1 & unfound_end==1 & female==0			

						
					
						foreach z in l10 l25 l50{ 
							
							sum `var'`z' if assigned_final==0 & female==0
								local `var'`z'mean = r(mean)
								display ``var'`z'mean'
							
								ivregress 2sls `var'`z' S_* $controls_main (treated_1d = assigned_final) if female==0, cluster(cluster) nocons
								
								local obs`z' = e(N)
									display `obs`z''
									
								local treated`z'coeff = _b[treated_1d]
									display `treated`z'coeff'
									
								local treated`z'perc = _b[treated_1d]/``var'`z'mean'
									display `treated`z'perc'	
									
								local treated`z'se = _se[treated_1d]
									display `treated`z'se'
							
								qui testparm treated_1d
								local treated`z'pstat = r(p)
									
							matrix mat`var's = (`treated`z'coeff' \ `treated`z'se' \ `treated`z'perc'\ `treated`z'pstat' \ `obs`z'')
								matrix list mat`var's
							
							matrix `var' = nullmat(`var'), mat`var's
								matrix list `var'
								
							cap drop `var'`z'
						}
					
					// Big matrix
						matrix `g' = (nullmat(`g') \ `var')
							matrix list `g'
							
						local lbl : variable label `var'
						local rname `" `rname' "`lbl'" "'
						local rname `" `rname' "se" "% Change" "pstat" "Obs" "'
						display `rname'		
	
				
					}	
					
				// Set column names
					local cnames `" "Lower 0.1 SD" "Lower 0.25 SD" "Lower 0.5 SD"  "'	
							
				// Save table	
					xml_tab `g', save("$table.xml") cnames(`cnames') rnames(`rname') replace
			}	

	
			
		
	// APPENDIX TABLE D.9: PROGRAM IMPACTS ON MERCENARY PROXIES
	************************

	global table tableD9_$version
		cap erase $table.xml
		cap erase $table.txt	
		cap matrix drop E
	
		foreach x in $fightwar_ic_sens {
	 			
			sum `x' if assigned_final==0 & unfound_end==0 & female==0 & sample==1
				sca d_mu2 = r(mean)	
				
			sum `x' if unfound_end==0 & female==0 & sample==1
				sca d_N = r(N)	
				
			matrix E=nullmat(E)\(d_mu2, d_N)
		}	
			
	local cnames `" "Control Mean Male"  "Obs" "'
	local rname
	foreach x in $fightwar_ic_sens {
		local lbl : variable label `x'
		local rname `" `rname' "`lbl'" "'
	}	
	
	xml_tab E, save("$table.xml") replace noisily cnames(`cnames') rnames(`rname') font("Times New Roman" 10) format((SCLR0) (SCCR0 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3 NBCR3))

	global table tableD9b_$version
		cap erase $table.xml
		cap erase $table.txt	
		
		
		foreach y in $fightwar_ic_sens {
		
			local lab: var label `y'
			
			qui ivregress 2sls `y' S_* $controls_main (treated_1d = assigned_final) if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
			qui reg `y' S_* $controls_main assigned_final if sample==1 & female==0, cluster(cluster) nocons
			outreg2 using $table.xml, excel aster(se) bdec(3) br label drop (S_* $controls_main) ctitle (`lab')
				
		}					
		
	// APPENDIX FIGURE D.1: Imbens sensitivity analysis 
	**********************************
	/* For this graph, we use the command gsa_lma, which is a modified 
	vesion of Harada's gsa command. We have modified the code to allow 
	for more than 10 covariates, and have fixed a few other bugs that 
	arose with the implementation below. The ado-files for this command
	are available on the IPA dataverse page for this paper. */

	gen mobil_neg = -mobil_ic_z_end

	regress  mobil_neg assigned_pigs_poultry age_bas_noimp muslim_bas livespouse_bas children_bas 	///
	healthproblem_bas economicBLindex_bas agexperienceBLindex_bas 						///
	educationBLindex_bas psychosocialBLindex_bas aggressionBLindex_bas 					///
	warexperienceBLindex_bas mobilizationBLindex_bas patienceBLindex_bas R_1-R_8		///
	if sample==1 & female==0 & assigned_final == 1, cluster(cluster) nocons
	
	local thetahat = _b[assigned_pigs_poultry]
		
	gsa_lma mobil_neg assigned_pigs_poultry age_bas_noimp muslim_bas livespouse_bas children_bas 	///
	healthproblem_bas economicBLindex_bas agexperienceBLindex_bas 						///
	educationBLindex_bas psychosocialBLindex_bas aggressionBLindex_bas 					///
	warexperienceBLindex_bas mobilizationBLindex_bas patienceBLindex_bas R_1 R_2 R_3	///
	R_4 R_5 R_6 R_7 R_8 ///
	if sample==1 & female==0 & assigned_final == 1, tau(`=.5*`thetahat'') binu nplots(22)
	
	gr tw (fpfit gsa_partial_rsq_y gsa_partial_rsq_t) ///
	(sc gsa_partial_rsq_yx gsa_partial_rsq_tx, m(+))  ///
	, legend(off) ///
	scheme(s1color) text(.006 .47 "{&alpha}/{&delta} combinations that halve {&tau}") ///
	text(.002 .15 "{&larr} observed covariates") ///
	xtitle("Partial R{superscript:2} for treatment") ytitle("Partial R{superscript:2} for mobilization index")
	graph export imbens_mobilization.pdf, replace
	
	/* Do the same for illicit work hours */
	gen illicithrs_neg = -actillicit4whrs_v27d_end
	
	regress  illicithrs_neg assigned_pigs_poultry age_bas_noimp muslim_bas livespouse_bas children_bas 	///
	healthproblem_bas economicBLindex_bas agexperienceBLindex_bas 						///
	educationBLindex_bas psychosocialBLindex_bas aggressionBLindex_bas 					///
	warexperienceBLindex_bas mobilizationBLindex_bas patienceBLindex_bas R_1-R_8		///
	if sample==1 & female==0 & assigned_final == 1, cluster(cluster) nocons
	
	local thetahat = _b[assigned_pigs_poultry]
		
	gsa_lma illicithrs_neg assigned_pigs_poultry age_bas_noimp muslim_bas livespouse_bas children_bas 	///
	healthproblem_bas economicBLindex_bas agexperienceBLindex_bas 						///
	educationBLindex_bas psychosocialBLindex_bas aggressionBLindex_bas 					///
	warexperienceBLindex_bas mobilizationBLindex_bas patienceBLindex_bas R_1 R_2 R_3	///
	R_4 R_5 R_6 R_7 R_8 ///
	if sample==1 & female==0 & assigned_final == 1, tau(`=.5*`thetahat'') binu nplots(22) resolution(200)
	

	gr tw (fpfit gsa_partial_rsq_y gsa_partial_rsq_t if gsa_partial_rsq_t >.01) ///
	(sc gsa_partial_rsq_yx gsa_partial_rsq_tx, m(+))  ///
	, legend(off) ///
	scheme(s1color) text(.02 .4 "{&alpha}/{&delta} combinations that halve {&tau}") ///
	text(0.001 .13 "{&larr} observed covariates") ///
	xtitle("Partial R{superscript:2} for treatment") ytitle("Partial R{superscript:2} for illicit work hours")
	graph export imbens_illicitwrkhrs.pdf, replace
	
	
	// APPENDIX TABLE D.10: Heterogeneity by ethnic affiliation
	***************************************
	
	local i = 0
	foreach y in $agriculture $occ_choice $other_outcomes $fightwar_ic {
		local ++i
		local var_`i' = "`y'"
		qui sum `y' if sample==1 & female==0 & assigned_final == 0
			local cmean_`i' = r(mean)
		qui reg `y' krahn_bas assigned_final krahnXassigned S_* ${controls_main} if sample==1 & female==0, cluster(cluster)
		local j = 0
		foreach x in assigned_final krahnXassigned krahn_bas {
			local ++j
			local b_x`j'_`i' = _b[`x']
			local se_x`j'_`i' = _se[`x']
			local p_x`j'_`i' = 2*ttail(e(df_r),abs(_b[`x']/_se[`x']))
		}	
		/* Format Standard Errors */
		qui foreach x in _x1_`i' _x2_`i' _x3_`i' {
			local se`x' = round(`se`x'',.001)
			/* Fix rounding (Sometimes it rounds 1.234123 to 1.234000000001) */
				local dec = ""
				local dec = substr("`se`x''",strpos("`se`x''","."),.)
				if (strlen("`dec'")>3) local se`x' = substr("`se`x''",1,strpos("`se`x''",".")+3)
				if (strlen("`dec'")==3) local se`x' = "`se`x''0"
				if (strlen("`dec'")==2) local se`x' = "`se`x''00"
				if (strlen("`dec'")<2) local se`x' = "`se`x''000"
			/* Add asterisks and brackets */
			local se`x' = "[`se`x'']"
			if (`p`x''<=.1) local se`x' = "`se`x''*"
			if (`p`x''<=.05) local se`x' = "`se`x''*"
			if (`p`x''<=.01) local se`x' = "`se`x''*"
		}
		local N_`i' = e(N)
	}
	local I = `i'
	preserve
		clear
		qui set obs `I'
		foreach v in var cmean b_x1 se_x1 b_x2 se_x2 b_x3 se_x3 N {
			qui gen `v' = ""
			forv i = 1/`I' {
				qui replace `v' = "``v'_`i''" in `i'
			}
		}
		rename b_x1 assigned_b
		rename se_x1 assigned_se
		rename b_x2 interaction_b
		rename se_x2 interaction_se
		rename b_x3 krahn_b
		rename se_x3 krahn_se
		qui destring cmean *_b N, replace
		export excel tableD10.xlsx, sheet(raw) sheetreplace firstrow(var)
	restore
	
	
	// APPENDIX TABLE D.11: ECONOMIC OUTCOMES WITH POULTRY/PIGS INTERACTION	
	**************************************	
	
	gl table tableD11
				cap erase $table.xml
				cap erase $table.txt

	foreach y in  $agriculture $occ_choice $income $other_outcomes{
	
		local lab: var label `y'
		
		regress  `y' S_* $controls_main assigned_final assigned_pigs_poultry if sample==1 & female==0, cluster(cluster) nocons
		testparm assigned_pigs_poultry
		lincom assigned_final+assigned_pigs_poultry
						scalar Xsumcoeff5 = r(estimate)
							scalar Xsumpval5 = 2*ttail( e(N)-e(df_m) , abs(r(estimate)/r(se)))
							local Xsumse5 = r(se)
							local Xsumse5r = round(`Xsumse5', .001)
							local pstar5
							if Xsumpval5<=0.01 { 
								local pstar5 "*" 
							}
						 	if Xsumpval5<=0.05 { 
								local pstar5 "`pstar5'*" 
		 					}
							if Xsumpval5<=0.1 { 
								local pstar5 "`pstar5'*" 
							}
							local Xsumse5star "[`Xsumse5r']`pstar5'" 

		// Male Control Mean
		qui sum `y' if assigned_final==0 & sample==1 & unfound_end==0 & female==0
		local Y1mean = r(mean)
		* display `Y1mean'
		
		
		// Outreg
		outreg2 using $table.xml, excel aster(se) bdec(3) br label ctitle(`lab') drop(S_* $controls_main) /// 
		addstat(Male Control Mean, `Y1mean',  Pigs Treatment Effect, Xsumcoeff5, Pigs Pval, Xsumpval5) addtext (Pigs SE , "`Xsumse5star'") 
		
		
		
		}	
				
	
	// APPENDIX TABLE D.12: REBELLION OUTCOMES WITH POULTRY/PIGS INTERACTION	
	
			** See Table 5 **
			
			
// DELETING REDUNDANT TXT FILES
	local tabletxt table3b table4b table6b table7b tableB1b tableD2b tableD9b tableD34b tableD57b
	local tabletxtnover table5 tableD8a tableD11
	
	foreach x in `tabletxt' {
		cap erase `x'_${version}.txt
		foreach y in `tabletxtnover'{
			cap erase `y'.txt
		}
	}
	
	/* END OF PAPER */
