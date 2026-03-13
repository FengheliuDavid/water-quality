from transformers import pipeline
import pandas as pd

# Load Mistral model on GPU
print("Loading Mistral-7B-Instruct model...")
pipe = pipeline(
    "text-generation",
    model="mistralai/Mistral-7B-Instruct-v0.2",
    device_map="auto",          # Automatically use GPU if available
    torch_dtype="float16"       # Use FP16 to save memory

)
print("Mistral-7B-Instruct model loaded successfully.")

# Function to compare company names
def get_company_info(name1, name2):
    try:
        # Strict prompt
        prompt = f"""
        You are a company name matching assistant.  
        
        Your task: Determine whether the following two company names refer to **the same legal entity** or if name2 is a **verified subsidiary** of name1.  
        
        Rules:  
        - Return **1** ONLY if name1 and name2 are the same legal entity or a subsidiary.  
        - Return **0** if they are different, unrelated, or you are unsure.  
        - Respond with **ONLY the number 1 or 0**. Do not include explanations.  
        
        name1: {name1}  
        name2: {name2}  
        
        Answer:"""

        # Run the model
        output = pipe(prompt, max_new_tokens=2)
        #print(output[0]['generated_text'])
        response_text = output[0]['generated_text'].strip().split("\n")[-1]
        response_text = response_text.strip()[-1]
        #print(response_text)

        # Enforce strict output
        if response_text.startswith("1"):
            return 1
        elif response_text.startswith("0"):
            return 0
        else:
            print(f"Unexpected response for ({name1}, {name2}): {response_text}")
            return "Error"

    except Exception as e:
        print(f"Error processing ({name1}, {name2}): {e}")
        return "Error"

# Process the DataFrame
def process_df(df, name1_col, name2_col, output_file_name):
    df["is_match"] = ""
    
    total_rows = len(df)

    for index, row in df.iterrows():
        print("----------------------------")
        print(f"Processing row {index}/{total_rows}...")
        name1 = row[name1_col]
        name2 = row[name2_col]

        match_result = get_company_info(name1, name2)
        df.at[index, "is_match"] = match_result

        print(f"Processed: {name1}, {name2} -> {match_result}")

    # Save result
    df.to_csv(f"{output_file_name}", index=False)
    print("Results saved.")
    return df

# Example: Load your CSV
df = pd.read_csv("./matched_data_pe_1n.csv")
#df1 = df.iloc[:5, :]  # Adjust the range for testing
process_df(df, "target_name", "PRIMARY_NAME", "matched_data_pe_1n_checked.csv")
