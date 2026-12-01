package main

func compute1(ids []entry) (int) {
	l := len(ids)
	return ids[l-3].id * ids[l-2].id * ids[l-1].id
}
