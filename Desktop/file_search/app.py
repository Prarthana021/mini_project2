from flask import Flask, request, jsonify, render_template
from werkzeug.utils import secure_filename
import os
import time
from dotenv import load_dotenv
from google import genai
from google.genai import types
from google.cloud import aiplatform
import google.auth

load_dotenv()

app = Flask(__name__)
app.config["MAX_CONTENT_LENGTH"] = 100 * 1024 * 1024
app.config["UPLOAD_FOLDER"] = "uploads"

os.makedirs(app.config["UPLOAD_FOLDER"], exist_ok=True)

ALLOWED_EXTENSIONS = {"pdf", "txt", "doc", "docx", "md"}

from config import VERTEX_PROJECT_ID, GEN_MODEL, LOCATION


def init_clients():
    credentials, project = google.auth.default()

    aiplatform.init(project=VERTEX_PROJECT_ID, location=LOCATION)

    api_key = os.environ.get("GOOGLE_API_KEY")
    if not api_key:
        raise ValueError(
            "GOOGLE_API_KEY environment variable not set. "
            "File Search requires API key from your Vertex AI project. "
            "Create an API key at: https://console.cloud.google.com/apis/credentials?project=vertexproductivityassessment "
            "Then paste it in the .env file: GOOGLE_API_KEY=your-api-key"
        )

    client = genai.Client(api_key=api_key)

    return client


file_search_client = None


def get_file_search_client():
    global file_search_client
    if file_search_client is None:
        file_search_client = init_clients()
    return file_search_client


def allowed_file(filename):
    return "." in filename and filename.rsplit(".", 1)[1].lower() in ALLOWED_EXTENSIONS


@app.route("/")
def index():
    return render_template("index.html")


@app.route("/api/upload", methods=["POST"])
def upload_file():
    filepath = None
    try:
        if "file" not in request.files:
            return jsonify({"error": "No file provided"}), 400

        file = request.files["file"]
        if file.filename == "":
            return jsonify({"error": "No file selected"}), 400

        if not allowed_file(file.filename):
            return jsonify({"error": "File type not allowed"}), 400

        filename = secure_filename(file.filename)
        filepath = os.path.join(app.config["UPLOAD_FOLDER"], filename)
        file.save(filepath)

        store_name = request.form.get("store_name", "medical-file-search-store")
        display_name = request.form.get("display_name", filename)

        client = get_file_search_client()

        # Try to get existing store or create new one
        file_search_store = None
        store_name_for_upload = None

        try:
            file_search_store = client.file_search_stores.get(
                name=f"fileSearchStores/{store_name}"
            )
            # Check if we got a valid store object
            if isinstance(file_search_store, str):
                # If it's a string, treat it as the store name
                store_name_for_upload = file_search_store
            elif hasattr(file_search_store, "name"):
                store_name_for_upload = file_search_store.name
            else:
                raise ValueError(
                    f"Invalid store object type: {type(file_search_store)}"
                )
        except Exception as e:
            # Create new store if get fails
            try:
                file_search_store = client.file_search_stores.create(
                    config={"display_name": store_name}
                )
                # Handle the response
                if isinstance(file_search_store, str):
                    store_name_for_upload = file_search_store
                elif hasattr(file_search_store, "name"):
                    store_name_for_upload = file_search_store.name
                else:
                    raise ValueError(
                        f"Created store has invalid type: {type(file_search_store)}"
                    )
            except Exception as create_error:
                raise ValueError(f"Failed to create store: {str(create_error)}")

        # Final validation
        if not store_name_for_upload or not isinstance(store_name_for_upload, str):
            raise ValueError(
                f"Invalid store name: {store_name_for_upload} (type: {type(store_name_for_upload)})"
            )

        operation = client.file_search_stores.upload_to_file_search_store(
            file=filepath,
            file_search_store_name=store_name_for_upload,
            config={
                "display_name": display_name,
            },
        )

        # Get operation name safely
        operation_name = None
        if isinstance(operation, str):
            # If operation is already a string (operation name), use it directly
            operation_name = operation
            operation = None  # Set to None since we only have the name
        elif hasattr(operation, "name"):
            # If operation is an object with name attribute
            operation_name = str(operation.name)  # Convert to string to be safe
        else:
            # Try to convert operation to string or get its representation
            operation_name = str(operation) if operation else None
            operation = None

        # Poll for completion only if we have a valid operation object
        if operation and hasattr(operation, "done"):
            max_attempts = 30
            attempt = 0
            while attempt < max_attempts and not operation.done:
                time.sleep(2)
                attempt += 1

                if operation_name:
                    try:
                        new_operation = client.operations.get(operation_name)
                        # Validate the returned operation
                        if new_operation is None:
                            break
                        if isinstance(new_operation, str):
                            # If it returns a string, that's the operation name, not the object
                            operation_name = new_operation
                            # Try to get the actual operation object
                            continue
                        if hasattr(new_operation, "done"):
                            operation = new_operation
                            # Update operation_name if it has a name attribute
                            if hasattr(operation, "name"):
                                operation_name = str(operation.name)
                        else:
                            # Operation doesn't have done attribute, assume it's complete
                            break
                    except Exception as poll_error:
                        # If polling fails, assume operation is complete or failed
                        print(f"Error polling operation: {poll_error}")
                        break
                else:
                    break

        if filepath and os.path.exists(filepath):
            os.remove(filepath)

        return jsonify(
            {
                "success": True,
                "message": "File uploaded and indexed successfully",
                "store_name": store_name_for_upload,
                "file_name": display_name,
            }
        )

    except Exception as e:
        if filepath and os.path.exists(filepath):
            os.remove(filepath)
        import traceback

        error_details = traceback.format_exc()
        print(f"Upload error: {str(e)}")
        print(f"Traceback: {error_details}")
        return jsonify({"error": str(e), "details": error_details[-500:]}), 500


@app.route("/api/query", methods=["POST"])
def query():
    try:
        data = request.json
        question = data.get("question")
        store_display_name = data.get("store_name", "medical-file-search-store")

        if not question:
            return jsonify({"error": "No question provided"}), 400

        client = get_file_search_client()

        # Find store by display_name instead of name
        # Google creates stores with generated names, so we need to search by display_name
        file_search_store = None
        store_name_for_query = None

        try:
            # List all stores and find the one with matching display_name
            for store in client.file_search_stores.list():
                if (
                    hasattr(store, "display_name")
                    and store.display_name == store_display_name
                ):
                    file_search_store = store
                    store_name_for_query = (
                        store.name if hasattr(store, "name") else None
                    )
                    break

            # If not found by display_name, try the old method as fallback
            if not file_search_store:
                try:
                    file_search_store = client.file_search_stores.get(
                        name=f"fileSearchStores/{store_display_name}"
                    )
                    store_name_for_query = (
                        file_search_store.name
                        if hasattr(file_search_store, "name")
                        else None
                    )
                except Exception:
                    pass

        except Exception as e:
            return (
                jsonify(
                    {
                        "error": f"File search store not found. Please upload files first. Error: {str(e)}"
                    }
                ),
                404,
            )

        if not store_name_for_query:
            return (
                jsonify(
                    {
                        "error": f"File search store '{store_display_name}' not found. Please upload files first."
                    }
                ),
                404,
            )

        response = client.models.generate_content(
            model=GEN_MODEL,
            contents=question,
            config=types.GenerateContentConfig(
                tools=[
                    types.Tool(
                        file_search=types.FileSearch(
                            file_search_store_names=[store_name_for_query]
                        )
                    )
                ]
            ),
        )

        answer = response.text
        citations = []

        if hasattr(response, "candidates") and len(response.candidates) > 0:
            if hasattr(response.candidates[0], "grounding_metadata"):
                grounding_metadata = response.candidates[0].grounding_metadata
                if hasattr(grounding_metadata, "grounding_chunks"):
                    for chunk in grounding_metadata.grounding_chunks:
                        if hasattr(chunk, "chunk"):
                            chunk_data = chunk.chunk
                            citations.append(
                                {
                                    "file_name": getattr(
                                        chunk_data, "file_name", "Unknown"
                                    ),
                                    "chunk_index": getattr(
                                        chunk_data, "chunk_index", None
                                    ),
                                }
                            )

        return jsonify({"success": True, "answer": answer, "citations": citations})

    except Exception as e:
        return jsonify({"error": str(e)}), 500


@app.route("/api/stores", methods=["GET"])
def list_stores():
    try:
        client = get_file_search_client()
        stores = []
        for store in client.file_search_stores.list():
            # Ensure store is an object with name attribute
            if isinstance(store, str):
                # If store is a string, skip it or handle differently
                continue
            if not hasattr(store, "name"):
                # Skip stores without name attribute
                continue
            stores.append(
                {
                    "name": store.name,
                    "display_name": getattr(store, "display_name", ""),
                    "create_time": str(getattr(store, "create_time", "")),
                }
            )
        return jsonify({"success": True, "stores": stores})
    except Exception as e:
        return jsonify({"error": str(e)}), 500


@app.route("/api/stores/<store_id>", methods=["DELETE"])
def delete_store(store_id):
    try:
        client = get_file_search_client()
        store_name = f"fileSearchStores/{store_id}"
        client.file_search_stores.delete(name=store_name, config={"force": True})
        return jsonify({"success": True, "message": "Store deleted successfully"})
    except Exception as e:
        return jsonify({"error": str(e)}), 500


if __name__ == "__main__":
    app.run(debug=True, host="127.0.0.1", port=5001)
