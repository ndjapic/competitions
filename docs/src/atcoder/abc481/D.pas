program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Collections, Generics.Defaults, Math;
const
	NN = 200 * 1000;
type
	TPath = record
		a, d: int32;
	end;
	THeap<_T> = class
	private
		FItems: TList<_T>;
		FComparer: IComparer<_T>;
		function Favorite(u: SizeInt): SizeInt;
		function GetItem(Index: SizeInt): _T;
		function GetCount: SizeInt;
	public
		constructor Create(AComparer: IComparer<_T>);
		destructor Destroy; override;
		procedure Push(Item: _T);
		function Pop: _T;
		property Count: SizeInt read GetCount;
		property Items[Index: SizeInt]: _T read GetItem; default;
	end;
var
	n, m, s, t, a, b, j, c, d: int32;
	u, v: TPath;
	pq: THeap<TPath>;
	adj: array [1 .. NN] of tlist<int32>;
	dist: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

// HeapCompare
function HeapCompare(constref Lhs, Rhs: TPath): int32;
begin
	Result := CompareValue(Lhs.d, Rhs.d);
end;

// THeap<_T>
function THeap<_T>.Favorite(u: SizeInt): SizeInt;
var
	v: SizeInt;
begin
	v := u * 2 + 2;
	if (v >= Count) or (FComparer.Compare(FItems[v-1], FItems[v]) < 0) then
		dec(v);
	Result := v;
end;

function THeap<_T>.GetItem(Index: SizeInt): _T;
begin
	Result := FItems[Index];
end;

function THeap<_T>.GetCount: SizeInt;
begin
	Result := FItems.Count;
end;

constructor THeap<_T>.Create(AComparer: IComparer<_T>);
begin
	Inherited Create;
	FItems := TList<_T>.Create;
	FComparer := AComparer;
	{FItems.OwnsObjects := False;}
end;

destructor THeap<_T>.Destroy;
begin
	FItems.Free;
	inherited Destroy;
end;

procedure THeap<_T>.Push(Item: _T);
var
	u, v: SizeInt;
begin
	v := Count;
	FItems.Add(Item);
	u := (v-1) div 2;
	while (v > 0) and (FComparer.Compare(FItems[v], FItems[u]) < 0) do begin
		FItems.Exchange(u, v);
		v := u;
		u := (v-1) div 2;
	end;
end;

function THeap<_T>.Pop: _T;
var
	u, v: SizeInt;
begin
	Result := FItems[0];
	FItems[0] := FItems[Count - 1];
	// If the Item itself needs to be freed, free it before deleting from the list
	FItems.Delete(Count - 1);

	u := 0;
	v := Favorite(u);
	while (v < Count) and (FComparer.Compare(FItems[v], FItems[u]) < 0) do begin
		FItems.Exchange(u, v);
		u := v;
		v := Favorite(u);
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, s, t);
	for a := 1 to n do adj[a] := tlist<int32>.create;
	pq := THeap<TPath>.Create(TComparer<TPath>.Construct(HeapCompare));

	for a := 1 to n do begin
		adj[a] := tlist<int32>.create;
		dist[a] := n;
	end;

	for j := 1 to m do begin
		readln(a, b);
		c := adj[a].count;
		adj[a].add(b);
		if (c > 0) and (adj[a][0] > b) then adj[a].exchange(0, c);
	end;

	dist[s] := 0;
	v.a := s;
	v.d := 0;
	pq.Push(v);

	while pq.Count > 0 do begin
		u := pq.Pop;
		a := u.a;

		if dist[a] = u.d then
			for b in adj[a] do begin
				d := u.d;
				if b > adj[a][0] then inc(d);

				if dist[b] > d then begin
					dist[b] := d;
					v.a := b;
					v.d := d;
					pq.Push(v);
				end;
			end;
	end;

	if dist[t] >= n then dist[t] := -1;
	writeln(dist[t]);
	for a := 1 to n do adj[a].free;
	pq.free;
end.
