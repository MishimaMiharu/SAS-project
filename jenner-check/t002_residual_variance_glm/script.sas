/*data processing*/
data temp1;
	set temp;
	last_vacant_duration = last_scraped - last_review;
	cummulation_duration = first_review - host_since;
	age = last_scraped - host_since;
	drop last_scraped last_review first_review host_since;
	if host_response_rate ^= 'nan' then host_response_rate_num = input(host_response_rate,percent.);
	else host_response_rate_num = .;
	if host_acceptance_rate ^= 'nan' then host_acceptance_rate_num = input(host_acceptance_rate,percent.);
	else host_acceptance_rate_num = .;
	drop host_response_rate host_acceptance_rate;	
	length district $10.;
	if neighbourhood = 0 then district = 'Jiading';
	else if neighbourhood = 1 then district = 'Fengxian';
	else if neighbourhood = 2 then district = 'Baoshan';
	else if neighbourhood = 3 then district = 'Chongming';
	else if neighbourhood = 4 then district = 'Xuhui';
	else if neighbourhood = 5 then district = 'Putuo';
	else if neighbourhood = 6 then district = 'Yangpu';
	else if neighbourhood = 7 then district = 'Songjiang';
	else if neighbourhood = 8 then district = 'Pudong';
	else if neighbourhood = 9 then district = 'Hongkou';
	else if neighbourhood = 10 then district = 'Jinshan';
	else if neighbourhood = 11 then district = 'Changning';
	else if neighbourhood = 12 then district = 'Minhang';
	else if neighbourhood = 13 then district = 'Qingpu';
	else if neighbourhood = 14 then district = 'Jing_an';
	else district = 'Huangpu';
	drop neighbourhood;	
	drop latitude longitude;	
	drop property_type;	
	drop bathrooms_text;
	rename num = bathrooms_num;
	rename share_private_NA = bathrooms_shared;
	rename half_full = bathrooms_half;	
	rename amenities = amenities_num;
run;

/*data processing*/
data temp3;
	set temp1;
	if host_response_time = ' ' then host_response_time = 'unsure';
	if review_scores_accuracy = . then review_scores_accuracy = 4;
	if review_scores_cleanliness = . then review_scores_cleanliness = 4;
	if review_scores_checkin  = . then review_scores_checkin = 4;
	if review_scores_communication = . then review_scores_communication = 4;
	if review_scores_location = . then review_scores_location = 4;
	if review_scores_value = . then review_scores_value = 4;
	if host_response_rate_num ^= . then host_response_rate_num = 0.945;
	if host_acceptance_rate_num ^= . then host_acceptance_rate_num = 0.878;
	where bathrooms_shared ^= .;
	drop host_total_listings_count;
	if price > 5000 then delete; 
	if bedrooms = . then delete;
	if beds = . then delete;
	if review_avg = . then review_avg = 0.349;
run;

/*boxcox*/
data temp4;
	set temp3;
	boxcox_price = (price**(-0.3)-1)/(-0.3);
run;

/*defining the corresponding dummy variable*/ 
data temp5;
	set temp4;
	if bathrooms_shared = 0 then bathrooms_reg = 0;
	else bathrooms_reg = 1;
	if room_type = 'Entire home/apt' then room_type_reg = 0;
	else if room_type = 'Shared room' then room_type_reg = 1;
	else room_type_reg = 2;
	if district = 'Jiading' then district_reg = 0;
	else if district = 'Chongming' then district_reg =1;
	else if district = 'Songjiang' then district_reg = 2;
	else district_reg = 3;
run;

data temp6;
	set temp5;
	log_accommodates = log(accommodates);
	log_price_std = log(price_std+0.001);
	e_review_scores_location = exp(review_scores_location);
	log_hostscore = log(hostscore + 2);
run;

proc glm data = temp6 plots=diagnostics(unpack);
	class bathrooms_reg room_type_reg district_reg;
	model boxcox_price = log_accommodates room_type_reg bathrooms_reg log_price_std 
	amenities_num e_review_scores_location log_hostscore district_reg
	log_accommodates*room_type_reg log_accommodates*bathrooms_reg e_review_scores_location*district_reg 
	bathrooms_reg*district_reg log_accommodates*log_price_std log_accommodates*log_hostscore 
	log_price_std*log_hostscore log_accommodates*e_review_scores_location log_price_std*amenities_num;
	where price_std ^= 0;
	output out = reg1_1(keep = _all_ r1_1 fv1_1) Residual = r1_1 Predicted = fv1_1;
run;

data reg2_1;
	set reg1_1;
	absr2_1 = abs(r1_1);
run;

proc glm data = reg2_1;
	model absr2_1 = fv1_1 fv1_1*fv1_1;
	output out = reg3_1 (keep = _all_ fv3_1) predicted = fv3_1;
run;
