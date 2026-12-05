# goal here is to output a single text file that has the sum of the total_incidence
#   columns for each out our output Incidence_Reports

# ______________________________________________________________________________

# For command line arguments.
import sys
#print ("This is the name of the script: ", sys.argv[0])
#print ("Number of arguments: ", len(sys.argv))
print (str(sys.argv)) #"The arguments are: "

# Output File Construction
#FILENAME = look up "command line argument"
filename = sys.argv[1] #"edgelist_test_dict.txt"
incidence_sums_temp = open("incidence_sums_temp.txt", 'a')

# to type into the VNC : find *.txt -exec python thesisnetworkanalysis.py {} \;
# ______________________________________________________________________________
# ______________________________________________________________________________
# Incidence Output

def create_edgelist_dict(filename):

    with open(filename, 'r') as file:
         rows = ( line.split('\n') for line in file )
         final_rows = ( row[0].split() for row in rows)
         listy = [row[0:] for row in final_rows]
    return(listy[1:])

edgelist = create_edgelist_dict(filename)
print(edgelist)

def output_sum(edgelist_input):
    # build list of unique run ids
    id_list = [i[0] for i in edgelist_input]
    id_list = set(id_list)
    list_of_unique_ids = []
    for number in id_list:
        list_of_unique_ids.append(number)
    # initialize incident infections count
    incident_infections_list = []        
    for j in list_of_unique_ids:
        incident_infections_count = 0
        for i in edgelist_input:
            if j==i[0] and int(i[3])==60:
                incident_infections_count = incident_infections_count + int(i[8])
        incident_infections_list.append(incident_infections_count)
        #print(incident_infections_list)
    return(incident_infections_list)

incidence_vals = output_sum(edgelist)
#print(incidence_vals)

# build list of unique run ids
def unique_run_ids(edgelist_input):
    id_list = [i[0] for i in edgelist_input]
    id_list = set(id_list)
    list_of_unique_ids = []
    for number in id_list:
        list_of_unique_ids.append(number)
    return(list_of_unique_ids)

unique_run_ids_list = unique_run_ids(edgelist)

output_dict = {unique_run_ids_list[i]: incidence_vals[i] for i in range(len(unique_run_ids_list))} 
#print(output_dict)

'''with open("RR_incidence_check.csv", "a") as fp:
    wr = csv.writer(fp, dialect='excel')
    wr.writerow(output_dict)'''

with open('RR_incidence_check.csv', 'w') as f:
    for key in output_dict.keys():
        f.write("%s,%s\n"%(key,output_dict[key]))
# ______________________________________________________________________________

# Output file ! Don't forget to add a index // title column with "FILENAME" addition

'''incidence_sums_temp.write("{filename}\t{totalinc}\n".format(
    filename=filename,
    totalinc=incidence))'''
