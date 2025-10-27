;;Algoritmo di Prim scritto in Common Lisp per il progetto d'esame di Linguaggi di Programmazione

;;definizione strutture dati
;;contiene liste che associano i nodi al grafo
(defparameter *vertices* (make-hash-table :test #'equal))
(defparameter *edges* (make-hash-table :test #'equal))
;;contiene gli identificatori dei grafi
(defparameter *graphs* (make-hash-table :test #'equal))
(defparameter *visited* (make-hash-table :test #'equal))
(defparameter *vertex-keys* (make-hash-table :test #'equal))
(defparameter *previous* (make-hash-table :test #'equal))
(defparameter *heaps* (make-hash-table :test #'equal))
(defparameter *heaps-map* (make-hash-table :test #'equal))

;;funzione che ritorna il graph ID
(defun graph-is-graph (graph-id)
  (let ((result (gethash graph-id *graphs*)))
    (values result)))


;;genera un grafo e lo inserisce in hash-table
;;verifica prima se non era già pre-esistente
(defun graph-new (graph-id)
  (or (gethash graph-id *graphs*)
      (setf (gethash graph-id *graphs*) graph-id)))               

;;rimuove tutte le istanze delle hash-table dal sistema
;;attenzione che per ora rimuove solo il grafo da *graphs*
(defun graph-destroy (graph-id)
  (when (null (graph-is-graph graph-id))
    nil)
  
  ;;elimina gli edge
  (maphash (lambda (key value)
             (when (equal (second value) graph-id ) 
               (remhash key *edges*)))           
           *edges*)
  ;;elimina i nodi
  (maphash (lambda (key value) 
             (when (equal (second value) graph-id)
               (remhash key *vertices*)))
           *vertices*)
  (remhash graph-id *graphs*))

;;aggiunge un vertice ad un grafo
;;devo decidere se lasciare error
(defun graph-new-vertex (graph-id vertex-id)
  (if (or (equal (graph-is-graph graph-id) nil) (equal vertex-id nil))
      nil    
      ;;assegna al valore associata la chiave la lista
      (setf (gethash (list 'vertex (graph-is-graph graph-id) vertex-id)
                     *vertices* )
	    (list 'vertex (graph-is-graph graph-id) vertex-id))))        

;;ritorna una lista dei vertici del grafo
(defun graph-vertices (graph-id)
  (let ((vertex nil))
    ;;applica ad ogni entry la funzione lambda che prende
    ;;in input la generica coppia chiave valore
    (maphash (lambda (key value)
               (when (equal (second key) (graph-is-graph graph-id))
                 (push value vertex )))
             *vertices*)
    (reverse  vertex)))

;;aggiunge un arco del grafo a *edges*
(defun graph-new-edge (graph-id vertexA-id vertexB-id &optional weight)
  (if (or (null (graph-is-graph graph-id))
          (or 
           (null (member (list 'vertex graph-id vertexA-id) 
                         (graph-vertices graph-id) :test #'equal))
           (null (member (list 'vertex graph-id vertexB-id) 
                         (graph-vertices graph-id) :test #'equal))
           ))
      nil;;il grafo non esiste
      (let ((ritorno nil)) (mapcar (lambda (lista)
                                     (when (or (equal (third lista)
						      vertexA-id) 
                                               (equal (third lista)
						      vertexB-id))
                                       (push (third lista) ritorno)))

                                   (graph-vertices (graph-is-graph graph-id)))
	   
           (cond
             ((and (= (list-length ritorno) 2 ) (string< (string vertexA-id)
							 (string vertexB-id))) 
              ;;elimino l'arco se già esiste.  
              (maphash (lambda (key val)
			 ;; (declare (ignore val))
			 (when (and (equal (first val) 'edge)
                                    (equal (second val) graph-id)
                                    (or (and (equal (third val) vertexA-id)
					     (equal (fourth val) vertexB-id))
					(and (equal (third val) vertexB-id)
					     (equal (fourth val) vertexA-id))))
                           (remhash key *edges*)))
                       *edges*)
              ;;aggiunta del nuovo arco. ho tolto weight dalla chiave
              (setf (gethash (list 'edge graph-id vertexA-id vertexB-id)
			     *edges*)
                    (list 'edge graph-id vertexA-id vertexB-id weight )))
             
             ((and (= (list-length ritorno) 2 ) (string< (string vertexB-id)
							 (string vertexA-id)))
              ;;elimino l'arco se già esiste. verrà sovrascritto 
              (maphash (lambda (key val)
			 ;;  (declare (ignore val))
			 (when (and (equal (first val) 'edge)
                                    (equal (second val) graph-id)
                                    (or (and (equal (third val) vertexA-id)
					     (equal (fourth val) vertexB-id))
					(and (equal (third val) vertexB-id)
					     (equal (fourth val) vertexA-id))))
                           (remhash key *edges*)))
                       *edges*)
              ;;aggiunta del nuovo arco. Ho tolto weight dalla chiave
              (setf (gethash (list 'edge graph-id vertexB-id vertexA-id)
			     *edges*)
                    (list 'edge graph-id vertexB-id vertexA-id weight)))
             ;;in tutti gli altri casi restituisce nil
             (t nil )))))

;;ritorna una lista di tutti gli archi presenti
(defun graph-edges (graph-id) 
  (let ((archi  nil))
    (maphash (lambda (key value)
               (when (equal (second key) (graph-is-graph graph-id))
                 (push value archi ))) 
             *edges*)
    archi))

;;restituisce in una lista tutti gli archi con i pesi W che congiungono
;;vertex-id
;;ai vertici N con passo 1.
(defun graph-vertex-neighbors (graph-id vertex-id)
  ;;simile a mapcar, ma può ritornare una lista minore
  (remove-if-not (lambda (lista) 
                   (when (or (equal (third lista) vertex-id)
			     (equal (fourth lista) vertex-id))
                     lista)) 
                 (graph-edges graph-id)))

;;ritorna una lista dei vertici adiacenti del vertice vertex-id appartenente
;;al graph-id
(defun graph-vertex-adjacents (graph-id vertex-id)
  
  (let ((adiacenza nil))  
    (mapcar (lambda (lista) 
              (if (equal (third lista) vertex-id)
                  (push (list 'vertex graph-id (fourth lista)) adiacenza)
                  ;;else
                  (push (list 'vertex graph-id (third lista)) adiacenza)))
            (graph-vertex-neighbors graph-id vertex-id))
    
    adiacenza))   

;;stampa una lista dei vertici e degli archi del grafo graph-id
(defun graph-print (graph-id)
  (mapc (lambda (lista)(format t "~a~%" lista )) (graph-vertices graph-id))
  (mapc (lambda (lista) (format t "~a~%" lista )) (graph-edges graph-id))
  nil)


;;MIN HEAP API

;;crea un nuovo heap e lo inserisce nella hash-table
(defun heap-new (heap-id &optional (capacity 42))
  (or (gethash heap-id *heaps*)
      (setf (gethash heap-id *heaps*)
            ;;quando viene creato l'heap ha zero elementi
            (list 'heap heap-id 0 (make-array capacity)))))


;;recupera l'heap con chiave heap-id
(defun heap-id (heap-id)
  (second (gethash heap-id *heaps*)))

;;recupera la dimensione dell'heap
(defun heap-size (heap-id)
  (third (gethash heap-id *heaps*)))

;;recupera la dimensione della struttura dati che contiene lo heap
(defun heap-actual-heap (heap-id)
  (fourth (gethash heap-id *heaps*)))

;;rimuove tutto lo heap indicizzato da heap-id e da heap-map
(defun heap-delete (heap-id)
  (maphash (lambda (key value)
             (declare (ignore value))
             (when (equal (first key) heap-id)
               (remhash key *heaps-map*)))
           *heaps-map* )
  (remhash heap-id *heaps*))

;;verifica che lo heap sia vuoto
(defun heap-is-empty (heap-id)
  (if (not (null (heap-id heap-id)))   
      (equal (heap-size (heap-id heap-id)) 0)
      nil))

;;verifica che lo heap non sia vuoto
(defun heap-is-not-empty (heap-id)
  (if (not (null (heap-id heap-id)))
      (not (equal (heap-size (heap-id heap-id)) 0))
      nil))

;;estrae l'elemento a chiave minima.
;;siccome stiamo parlando di un minHeap,si trova nella prima posizione
(defun heap-head (heap-id)
  (if (not (null(heap-id heap-id)))
      (aref (heap-actual-heap heap-id) 0)
      nil))



;;modifica il valore di una chiave associata ad un elemento
(defun heap-modify-key (heap-id new-key old-key V)
  (when (or (not (numberp new-key))
            (not (numberp old-key))
            (= old-key new-key)
            (not (nth-value 1 (gethash heap-id *heaps*)))
            (not (nth-value 1 (gethash (list heap-id V) *heaps-map*)))
            (not (= (first (aref (heap-actual-heap heap-id)
				 (gethash
				  (list heap-id V) *heaps-map*))) old-key)))
    (return-from heap-modify-key nil))

  ;;aggiorno alla nuova chiave
  (setf (aref (heap-actual-heap heap-id) 
              (gethash (list heap-id V) *heaps-map*)) (list new-key V ))
  
  (labels ((mentre (index)
             (when (> index 0)
               (let ((padre (aref (heap-actual-heap heap-id) 
                                  (first
				   (multiple-value-list (floor
							 (- index 1) 2)))))  

                     (figlio (aref (heap-actual-heap heap-id) index))
                     
                     (temp 0))    
                 (when (> (first padre) (first figlio))
                   ;;aggiorno heap-map scambiando padre e figlio
                   (setf temp (gethash (list heap-id 
                                             (second padre)) *heaps-map*))                
                   (setf (gethash (list heap-id 
                                        (second padre)) *heaps-map*) 
                         (gethash (list heap-id 
                                        (second figlio)) *heaps-map*))
                   (setf (gethash (list heap-id 
                                        (second figlio)) *heaps-map*) temp)
                   ;;effettivo scambio 
                   (rotatef (aref (heap-actual-heap heap-id) 
                                  (gethash (list heap-id
						 (second padre)) *heaps-map*))
                            (aref (heap-actual-heap heap-id)       
                                  (gethash
				   (list heap-id (second figlio))
				   *heaps-map*)))
                   ;;ricorsione 
                   
                   (mentre (first
			    (multiple-value-list (floor(- index 1) 2)))))))))
    (mentre  (gethash (list heap-id V) *heaps-map*)))
  t)

;;inserisce nello heap l'elemento V con chiave K
(defun heap-insert (heap-id K V)
  ;;per cambiare la chiave si usa la funzione apposita  
  (when (or (not (numberp K)) 
            (and (nth-value 1 (gethash (list heap-id V) *heaps-map*))
                 (and (equal (second (aref (heap-actual-heap heap-id) 
                                           (gethash
					    (list heap-id V) *heaps-map*))) V)
                      (not (= (first (aref (heap-actual-heap heap-id) 
                                           (gethash
					    (list heap-id V) *heaps-map*)))
			      K)))))
    (return-from heap-insert nil))  
  ;;se esiste già la coppia nodo e valore non la cambia.                        
  (when (null (nth-value 1 (gethash (list heap-id V) *heaps-map*))) 
    ;;l'inserimento aumenta di una unità la dimensione dello heap       
    (setf (third (gethash heap-id *heaps*)) (+ (heap-size heap-id) 1))
    ;;alla posizione del buffer inserisco il nodo + valore massimo.
    ;;la funzione modifica chiave provvede a mantenere la proprietà 
    ;;dello heap
    (setf (aref (heap-actual-heap heap-id) (- (heap-size heap-id) 1)) 
          (list MOST-POSITIVE-DOUBLE-FLOAT V))
    
    ;;aggiorno heap-map
    (setf (gethash (list heap-id V) *heaps-map*) (- (heap-size heap-id) 1))
    
    (heap-modify-key heap-id K MOST-POSITIVE-DOUBLE-FLOAT V))
  t)




;;espelle la testa dello heap, cioè l'elemento a chiave minima 
(defun heap-extract (heap-id) 
  (when (or (null (heap-id heap-id))
            (< (heap-size heap-id) 1)) 
    (return-from heap-extract nil))
  ;;estraggo la testa
  
  (let ((head  (heap-head heap-id)))
    ;;aggiorno gli indici della heap-map
    (remhash (list heap-id (second
			    (aref (heap-actual-heap heap-id) 0)))
	     *heaps-map*)
    
    (setf (gethash (list heap-id
			 (second (aref (heap-actual-heap heap-id) 
                                       (-
					(heap-size heap-id) 1))))
		   *heaps-map*) 0)
    ;;elimino il valore in testa 
    (setf (aref (heap-actual-heap heap-id) 0) 
          (aref (heap-actual-heap heap-id) (- (heap-size heap-id) 1)))

    
    ;;elimino l'ultimo elemento
    (setf (aref (heap-actual-heap heap-id) (- ( heap-size heap-id) 1)) nil)
    ;;riduco la dimensione dello heap
    (setf (third (gethash heap-id *heaps*)) (- (heap-size heap-id) 1))
    ;;implementazione della Min-heapify( a partire dall'indice zero)
    (labels ((heapify(index)
               (let ((min index)
                     (left (+ (* index 2) 1))
                     (right (+ (* index 2) 2))
                     (temp nil)                )
                 (when (and  (<= left (- (heap-size heap-id) 1 )) 
                             (> (first (aref
					(heap-actual-heap heap-id) min))
                                (first (aref
					(heap-actual-heap heap-id) left))))
                   (setf min left))
                 (when (and (<= right (- (heap-size heap-id) 1)) 
                            (> (first (aref
				       (heap-actual-heap heap-id) min))
                               (first (aref
				       (heap-actual-heap heap-id) right))))
                   (setf min right))
                 (when (null (equal min index))

                   ;;aggiorno heap-maps  
                   (setf temp (gethash
			       (list heap-id
				     (second (aref 
					      (heap-actual-heap heap-id)
					      index ))) *heaps-map*))                
                   (setf (gethash
			  (list heap-id (second 
                                         (aref
					  (heap-actual-heap heap-id)
					  index))) *heaps-map*) 
                         (gethash (list heap-id (second 
                                                 (aref
						  (heap-actual-heap heap-id)
						  min))) *heaps-map*))
		   
                   (setf (gethash (list heap-id (second 
                                                 (aref
						  (heap-actual-heap heap-id)
						  min))) *heaps-map*) temp)

                   ;;aggiorno l'actual heap
                   (setf temp (aref (heap-actual-heap heap-id) index))
                   
                   (setf (aref (heap-actual-heap heap-id) index)
                         (aref (heap-actual-heap heap-id) min))
                   
                   (setf (aref (heap-actual-heap heap-id) min) temp)

                   ;;ricorsione
                   (heapify min)))))
      (heapify 0))
    head))



;;stampa lo stato interno dello heap "heap-id"
(defun heap-print (heap-id) 
  (if (heap-id heap-id)
      (let ((ritorno t))
        (format t "Il nome dello Heap:~S~%" (heap-id heap-id))
        (format t "La dimensione del buffer dello Heap:~D~%"
		(heap-size heap-id))
        (when (heap-is-not-empty heap-id)
          (format t "Lo heap effettivo:~A~%"
		  (remove nil (heap-actual-heap heap-id))))
        ritorno)
      nil))

;;INTERFACCIA MST COMMON LISP


;;restituisce la chiave di un vertice del grafo specificato
(defun graph-mst-vertex-key (graph-id vertex-id)
  (cond  ((null (gethash (list 'vertex (graph-is-graph graph-id)
			       vertex-id) *vertices*)) 
          nil)
	 
         ((null (gethash (list 'vertex-key graph-id vertex-id) *vertex-keys*))
	  ;;se il valore non esiste, lo setta al massimo               
          (setf (gethash (list 'vertex-key graph-id vertex-id) *vertex-keys*)
                MOST-POSITIVE-DOUBLE-FLOAT))
	 ;;se il valore esiste, lo fornisce
	 (t (gethash (list 'vertex-key graph-id vertex-id) *vertex-keys*))))

;;ritorna il vertice genitore di vertex-id
(defun graph-mst-previous (graph-id vertex-id)
  (if (null (gethash (list 'vertex (graph-is-graph graph-id) vertex-id)
		     *vertices*)) 
      nil 
      ;;else
      (gethash (list 'previous graph-id vertex-id) *previous*)))   
;;implementazione algoritmo di Prim
(defun graph-mst-prim (graph-id source)
  ;;guardia
  (when (or (null (graph-is-graph graph-id))
            (null (member (list 'vertx graph-id source)
			  (graph-vertices graph-id))))
    nil)
  
  ;;Per ogni vertice del grafo inizializzo chiave e predecessore
  (mapcar (lambda (vertice)
            ;;inizializzo le keys
            (setf (gethash (list 'vertex-key graph-id (third vertice)) 
                           *vertex-keys*) MOST-POSITIVE-DOUBLE-FLOAT))
          (graph-vertices graph-id))
  ;;pongo a zero la chiave della sorgente
  (setf (gethash (list 'vertex-key graph-id source) *vertex-keys* ) 0)
  ;;inizializzazione coda min priorità
  (heap-new 'minHeap)
  (mapcar (lambda (vertice)
            (heap-insert 'minHeap MOST-POSITIVE-DOUBLE-FLOAT (third vertice)))
          (graph-vertices graph-id))
  ;;pongo a zero la chiave della sorgente anche nel minHeap
  (heap-modify-key 'minHeap 0 MOST-POSITIVE-DOUBLE-FLOAT source)   
  ;;ciclo sull'heap
  (loop while (heap-is-not-empty 'minHeap)
	do
	(let ((head (heap-extract 'minHeap)))
	  (setf (gethash (list 'mst graph-id (second head)) *visited*) head)   
	  (mapcar (lambda (ad)
                    (let* ((adiacenza (third ad))
                           (adWeight  (or   
                                       (fifth (gethash (list 'edge graph-id
							     (second head)
							     adiacenza)
						       *edges*))
                                       ;;else
                                       (fifth (gethash
					       (list 'edge graph-id
						     adiacenza
						     (second head))
					       *edges*)))))
                      (when (and  adWeight
				  (null (gethash
					 (list 'mst graph-id adiacenza)
					 *visited*))
				  (< adWeight
				     (graph-mst-vertex-key
				      graph-id adiacenza)))
			
			;;decremento la chiave
			(heap-modify-key 'minHeap adWeight 
					 (graph-mst-vertex-key
					  graph-id adiacenza)
					 adiacenza)
			
			;;aggiorno chiave e predecessore
			(setf (gethash (list 'vertex-key graph-id adiacenza)
				       *vertex-keys*) adWeight)
			
			(setf (gethash
			       (list 'previous graph-id adiacenza) *previous*)
			      (second head)))))


                  
		  ;;ciclo la lista degli adiacenti di minHeap head
		  (graph-vertex-adjacents graph-id (second head)))))
  nil)



;; ritorna una lista del MST     
(defun graph-mst-get (graph-id source)
  (let ((lista nil)
        (lista-app nil))
    (labels ((ricorsione (nodo)
               (mapcar ( lambda(adiacente)
                         
                         (when (equal (graph-mst-previous graph-id
							  (third adiacente))
				      nodo)
                           (if (string< (string nodo) (string
						       (third adiacente))) 
                               (setf  lista-app 
                                      (gethash
				       (list 'edge graph-id nodo
					     (third adiacente)) *edges*))
                               ;;else
                               (setf lista-app 
                                     (gethash
				      (list 'edge graph-id
					    (third adiacente) nodo) *edges*)))
                           

                           (push lista-app lista)
                           (ricorsione (third adiacente))))
                       (graph-vertex-adjacents graph-id nodo))
               ;;reset lista di appoggio
               (setf lista-app nil)))
      ;;chiamata labels
      (ricorsione source))
    (setf lista (nreverse lista))
    lista))






















