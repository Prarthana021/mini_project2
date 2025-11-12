# Medical File Search Engine

A Flask-based medical search engine that uses Google File Search API for RAG and Vertex AI Gemini 2.5 Flash for generating answers from clinical documents.

## Setup

### 1. Install Dependencies

```bash
pip install -r requirements.txt
```

### 2. Configure Google Cloud Authentication

```bash
gcloud auth application-default login
gcloud config set project vertexproductivityassessment
gcloud auth application-default set-quota-project vertexproductivityassessment
```

### 3. Create API Key for File Search

File Search API requires an API key (even when using Vertex AI project). Create one from your GCP project:

1. Go to [Google Cloud Console - APIs & Services - Credentials](https://console.cloud.google.com/apis/credentials?project=vertexproductivityassessment)
2. Make sure project `vertexproductivityassessment` is selected
3. Click "Create Credentials" → "API Key"
4. Copy the API key
5. Set it as an environment variable:

```bash
export GOOGLE_API_KEY="your-api-key-here"
```

To make it permanent, add it to your shell profile (`~/.zshrc` or `~/.bashrc`):

```bash
echo 'export GOOGLE_API_KEY="your-api-key-here"' >> ~/.zshrc
source ~/.zshrc
```

**Note:** Even though File Search uses API key authentication, it still uses Gemini models and will bill to your Vertex AI project.

### 4. Verify Configuration

Ensure your `config.py` has the correct settings:

- VERTEX_PROJECT_ID = "vertexproductivityassessment"
- GEN_MODEL = "gemini-2.5-flash"
- LOCATION = "us-central1"

### 5. Run the Application

```bash
python app.py
```

The application will be available at `http://localhost:5001`

## Usage

1. Upload clinical documents (PDF, TXT, DOC, DOCX, MD) using the upload interface
2. Wait for files to be indexed (this may take a few moments)
3. Ask medical questions like:
   - "Who has diabetes?"
   - "Who qualifies for drug trial X based on condition Y?"
4. View answers with citations from your uploaded documents

## API Endpoints

- `POST /api/upload` - Upload file to File Search store
- `POST /api/query` - Ask question with File Search + Vertex AI
- `GET /api/stores` - List file search stores
- `DELETE /api/stores/<store_id>` - Delete file search store
