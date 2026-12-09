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

proc sgplot data = temp4;
	histogram boxcox_price;
run;

/*variable selection*/
*rough modeling;
proc glm data = temp4 plots = diagnostics(unpack);
	class host_response_time host_is_superhost host_identity_verified 
	room_type has_availability instant_bookable district bathrooms_shared bathrooms_half deslang hostlang;
	model boxcox_price = host_response_time--amenities_num minimum_nights--district;
run;
*variable select by lasso;
proc glmselect data = temp4 plots (stepaxis = normb) = all;
	class host_response_time host_is_superhost host_identity_verified 
	room_type has_availability instant_bookable district 
	bathrooms_shared bathrooms_half deslang hostlang;
	model boxcox_price = host_response_time--amenities_num minimum_nights--district
	/selection=lasso(stop = aic choose = aic);
run;
